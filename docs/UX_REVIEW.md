# Plotwise UX / UI review

27 Nov 2026. Reviewed in the browser at 1440 × 900 (a common laptop size), with the plant-growth
example loaded, plus every module page. Focus: how often you must scroll or search to find an option.
Status: Phase 1 done on 27 Nov 2026 (see section 5); phases 2 and 3 not started.

## 1. What I measured

| Page | Page height (screen = 900 px) | Controls on the page | Controls below the first screen | Notes |
|---|---|---|---|---|
| Start | 1,187 px | 4 entry cards + 7 module cards | Modules row partly below | Good entry point |
| Data | 1,088 px | 20 | 4 | Sidebar holds table actions, design, import, rename |
| Analyze (before Run) | 2,054 px (2.3 screens) | 17 | 6 | **Run button at 1,925 px**: two screens down, under Step 1, Step 2 and the checks |
| Analyze (with result) | 2,187 px | 25 | 14 | Methods at 1,229 px, references at 1,805 px |
| Graph | 900 px, sidebar 1,552 px | **245 inputs in the sidebar** | 14 visible below | 10 accordion sections + 7 nested "details" panels; the graph-type gallery (18 tiles) takes the top of the sidebar |
| Figure | sidebar 1,305 px | 18 | 4 | |
| Learn | 1,609 px | 9 | 6 | Works well |
| qPCR | 943 px | 17 | 4 | Run button pinned at the bottom of the sidebar: the best pattern in the app |
| Enzyme kinetics | 1,493 px | 30 | 7 | 25 accordions, 20 details |
| *Drosophila* | 2,045 px | 23 | 1 | 7 sub-tabs; the last ones are cut off at the right edge. 42 accordions, 36 details |
| Whole app | | | | **26,704 HTML elements** at start-up: every module, lesson and style panel is drawn even if never opened |

Visual system:
- **Font sizes:** 11 different sizes on one page, from 9 px to 16.6 px. The 9–10 px text is below a comfortable reading size.
- **Colours:** 61 different hard-coded colours in `styles.css` (1,291 lines); no shared colour tokens.
- **CSS overrides:** 40 `!important` rules.
- **Dark mode:** none.

## 2. Main problems

### A. You have to hunt for options

1. **Graph settings are a long list to scroll.**
   - 245 controls sit in nested accordions. To change the legend position you open "Legend". For a gridline you open "Text & style" and then a nested "Gridlines, frame & aspect ratio".
   - Nothing tells you where a setting lives. The only way to find one is to open sections one by one.
2. **The main action is out of sight on Analyze.**
   - The Run button sits under the goal list, the analysis-plan card and the checks.
   - After a result appears, the report, methods and references form one long column.
3. **Module pages put explanations before controls.**
   - The sidebar opens with a paragraph of text, then the example picker, import, and only then the settings.
   - Style settings for module graphs sit in a collapsed panel under each graph, so each sub-tab repeats the same long panel.
4. **Search only covers tests and modules.** Quick Jump (⌘K) is already there and works well. But it can't find a setting ("legend", "font size", "TIFF"), a page or a lesson.

### B. Hard to know where you are

5. **Modules have no place in the top bar.**
   - The seven modules open as hidden pages, so no tab is highlighted.
   - The only way back is "Back to Start".
   - There is no way to go from one module to another without the Start page or Quick Jump.
6. **Every module is laid out differently.**
   - qPCR: sub-tabs on top, with the back link in the sidebar.
   - Advanced: a page header plus a sidebar.
   - *Drosophila*: 7 sub-tabs that overflow the width.
   - Biochemistry: its own pattern again.
7. **Repeated content.** The "why these tests work together" box appears both in Step 2 and in the result card.

### C. Look and feel

8. **There is no clear type scale.** Section titles, card headers and labels are close in size and weight, so the eye has no anchor. The smallest text (9–10 px) is hard to read on a laptop.
9. **Most blocks look the same.** They are white cards with thin borders, so the results, the "what next" box and the cautions don't stand out from the rest.
10. **No design tokens.** Colours and sizes are written into the CSS one by one. That makes the look hard to keep consistent and rules out dark mode.
11. **Slow first load.** About 27,000 elements are drawn at start-up for pages most people never open.

## 3. Recommendations (in order of value for effort)

### Phase 1: stop the hunting (largest effect)

| # | Change | Fixes |
|---|---|---|
| 1 | **Pinned action bar on Analyze.** Keep the chosen test and the Run button pinned at the bottom of the left column, as qPCR already does. After a choice, collapse Step 1 into a one-line summary with "Change". | A2 |
| 2 | **Graph settings: search + essentials + rail.** Add a search box at the top of the sidebar that filters every control by its label and opens the right section (typing "legend" shows only the legend controls). Under it, an always-visible **Essentials** block: title, axis labels, colours, font size, width × height, export. Replace the stacked accordions with a narrow **icon rail** (Type · Data order · Colours · Points · Axes · Text · Legend · Significance · Annotate · Export); one section shows at a time, with no nested "details". | A1 |
| 3 | **Graph type moves out of the sidebar.** Show the current type as a button above the graph ("Scatter dot ▾"); clicking it opens the visual gallery as a pop-over. This frees the top of the sidebar for settings. | A1 |
| 4 | **Click the graph to edit it.** Clicking an axis, the legend or a title opens its settings section. Clicking a point already opens the data inspector, so this extends that. | A1 |
| 5 | **"Modules" menu in the top bar** listing all 7 modules, highlighted when you are in one. | B5 |
| 6 | **Module sub-tabs as a left list** (as on the Learn page) instead of tabs that overflow. | B6 |
| 7 | **Minimum text size 12 px.** Replace the 9–11 px sizes. | C8 |

### Phase 2: one way of working everywhere

| # | Change | Fixes |
|---|---|---|
| 8 | **Quick Jump becomes a command palette.** It finds tests, modules and pages, plus settings ("legend position" opens Graph → Legend with the field highlighted), lessons and actions ("export TIFF", "pin to figure", "save project"). | A4 |
| 9 | **Results in tabs:** Summary · Tables · How to report · Methods & script · References, with the three headline numbers kept at the top. | A2 |
| 10 | **One module shell for every module.**<br>• **Header:** module name, Example, Import, Template and Help (the description moves into a Help pop-over).<br>• **Left rail:** sub-analyses.<br>• **Main area:** settings and results, with a pinned Run bar.<br>• **Graph styling:** one shared "Style" drawer with the same rail and search as the Graph page, instead of a panel under every graph. | A3, B6 |
| 11 | **Remove repeated blocks**, for example by showing the "why these tests" box only in Step 2 and linking to it from the result. | B7 |

### Phase 3: theme and polish

| # | Change | Fixes |
|---|---|---|
| 12 | **Design tokens.**<br>• **Colours:** one palette (primary, surface, border, text, muted, success, warning, danger, info) as CSS variables through `bslib::bs_theme()`, used everywhere instead of the 61 hard-coded colours.<br>• **Spacing:** steps of 4 or 8 px.<br>• **Type scale:** 12 / 13 / 14 / 16 / 20 / 24 px.<br>• **Clean-up:** remove the `!important` rules. | C8–C10 |
| 13 | **Visual hierarchy:**<br>• a clear page title and subtitle;<br>• result cards with a coloured top strip for the verdict;<br>• a tinted "What next" panel;<br>• cautions in one consistent amber style;<br>• quieter borders, more white space between groups. | C9 |
| 14 | **Dark mode** (follows the system setting, plus a switch), built on the tokens. Graph exports keep their own white background. | C10 |
| 15 | **Draw pages only when first opened** (modules, lessons, style panels). This should cut the start-up page size sharply and make the app feel faster. | C11 |
| 16 | **Accessibility pass:** contrast of muted text, visible keyboard focus, labels on icon-only buttons, and checks at 1280 × 720 (smaller laptops) and 1920 × 1080. | all |

## 4. Suggested order of work
1. Phase 1, items 1–7: about 2 sessions. Each item can be tested on its own in the browser.
2. Phase 2: about 2–3 sessions. The module shell is the largest piece.
3. Phase 3: about 2 sessions. Tokens first, then dark mode and lazy drawing.

How to check each change: re-run the measurements in section 1. Targets:
- Run and Export visible without scrolling;
- Graph sidebar no taller than the screen with one section open;
- any setting reachable in two clicks or one search;
- no text below 12 px;
- start-up element count down by at least half.

## 5. Phase 1: what was done (27 Nov 2026)

| Item | Change | Where |
|---|---|---|
| 1 | Analyze: Run button in a bar pinned to the bottom of the window, showing the selected analysis | `ui_analyze()`, `output$run_bar_label`, `.pw-run-bar` |
| 2 | Graph settings: search box (filters every control by label, highlights matches); **Essentials** view (title, axis titles, Y range, colours, font, legend position, points, error bars, size, export) shown by default; a rail of 11 sections showing one section at a time; nested "details" shown as plain sub-headings | `graph_settings_nav()`, `GRAPH_SECTIONS`, `app.js` (`pwGraphSection`, `pwGraphSearch`) |
| 3 | Graph type: button above the graph ("Graph type: Scatter dot ▾") opens the gallery; it closes and the label updates after a choice | `ui_graph()`, `#pw-type-drawer` |
| 4 | Interactive view: clicking the title, an axis or the legend opens that section with the field focused (points still open the data editor) | `app.js` (uses Shiny's coordmap) |
| 5 | Top bar: **Modules** menu with all 7 modules; highlighted while you are in one | `app_ui()` (`nav_menu`) |
| 6 | *Drosophila*: the 7 assays listed in the sidebar instead of tabs that ran off the screen; the intro text shortened | `ui_drosophila()`, `DROSO_TABS` |
| 7 | Minimum text size 12 px (including slider labels) | `styles.css` |
| + | **Interactive vs Print preview made distinct**: a two-option switch with icons (blue Interactive, teal Print preview); a coloured banner under it saying which view you are in. Interactive: "fitted to this window; sizes are approximate; check Print preview before exporting". Print preview: "exactly what the exported file will look like: 5 × 4 in · 300 dpi · PNG" with a "Change size" link. The card frame takes the same colour, and Print preview shows the graph as a sheet of paper on a hatched desk. Export says it uses the Print preview size | `ui_graph()`, `.pw-viewswitch`, `.pw-mode-banner`, `.pw-paper` |

Measured after the change (1440 × 900):
- **Analyze:** Run is always visible.
- **Graph sidebar:** Essentials fits in one screen. A search for "legend" shows only the 8 legend controls. Clicking the Y-axis title opens Axes with the field focused.
- **Text size:** no text below 12 px on Start, Analyze or Graph.

Tests: `tests/testthat/test-ux-phase1.R`. Every rail section must exist as a panel, every Essentials id must exist on the page, and the Modules menu, Run bar and *Drosophila* list must be present.

### Follow-up: module cards and module grouping (27 Nov 2026)
- **Start page cards:** each card now shows a title and one short line (for example "Relative expression, MIQE 2.0"). The full description is in the card's tooltip. Cards are grouped as Plan, Lab workflows and Statistics.
- **Modules menu:** uses the same three groups, with headers.
- **Merged: propensity score matching into Advanced analyses.**
  - It sits in "Observational studies (causal)" with IPTW and mediation, the related methods for the same question.
  - It keeps its existing workspace (overlap, balance, effect, report, undo, matched data to the Data page; checked against MatchIt), opened from Advanced. Its back link returns to Advanced.
  - It no longer has its own Start card or menu item.
- **Kept separate: Batch correction.** It produces a corrected dataset to continue with (design check, before/after, export), which is a data-preparation workflow, not an analysis. It now sits with the other lab workflows.
- **Kept separate: Sample size, qPCR, Enzyme kinetics and *Drosophila*.** Each is a distinct planning or lab workflow.


### Follow-up: Model organisms (28 Nov 2026)
- New **Model organisms** module (mouse, rat, zebrafish) built with the same page code as Advanced analyses (`adv_module_ui()` / `adv_module_server()`).
- **Merged: Drosophila assays into Model organisms**, at the owner's request. Each fly assay is listed under "Drosophila (fruit fly) assays" and opens the existing workspace at that assay; the workspace's back link returns to Model organisms. There is no separate Start card, and its menu item is hidden.
- Drosophila now uses a fruit-fly icon (an inline SVG, because Font Awesome has no fly) instead of the bug icon.
- The page HTML is now rendered once and cached (`cached_page_ui()`). Rendering took about 2 s per request, so repeated requests to "/" (reloads, launcher checks) could keep R busy.

## Modules and Learn: audit (10 Dec 2026)

Checked in the browser at 1440 × 900 (Drosophila lifespan workspace, Open in Graph Editor, Learn → Graphs explained) and in code. For every Drosophila graph, a script drew the graph twice, changing one setting, and compared the drawn layers, labels and theme.

### Which module graphs can be edited

| Module | Graph | "Adjust the graph" panel | Open in the Graph editor |
|---|---|---|---|
| Drosophila | lifespan, sleep (DAM), behaviour, metabolism, neurological, development, crosses (7 tabs, 18 assays) | yes, one per tab | lifespan, behaviour, metabolism, neurological; not sleep, development, crosses |
| Enzyme kinetics | protein assay, progress, kinetics, biophysics | yes (4) | progress, kinetics, biophysics; not protein assay |
| qPCR | expression | yes | "Open this gene" |
| qPCR | amplification curves, reference-gene stability | no | no |
| Batch correction | PCA, variance | yes (2) | no |
| Propensity matching | histogram, Love plot | yes (2) | "Compare matched outcome" |
| Advanced analyses, Mouse & rat, Zebrafish | one preview per method (about 36 methods) | **no** | no |
| Study design | study plot | **no** | no |
| Sample size | power curve | **no** | no |

What the panel offers in modules: colours (scheme + one colour per group), point size/shape, line thickness, titles, axis limits, X label angle, style, font, size, footnote, legend position and frame, group order (some), bars/patterns and significance offset (some).

Never offered in a module (hidden behind `if (!module)`): annotations and inset, log/reversed/broken Y axis, Y number format, show or hide points, choosing significance pairs, size of labels inside the plot.

Probe result for the 18 Drosophila graphs: title, axis titles, line thickness, colours, Y limit, legend, font size and font change the graph in every case. Point size and shape do nothing on CCRT, viability, bang sensitivity and eye score (no points there). The eye-score plot also ignores colours and line thickness (it colours by score). The lifespan curve ignores point shape.

### Problems found

1. **Legends are hidden by default in every module graph with a panel.** The legend `selectInput` has no `selected`, so it takes the first choice, "Hidden". The builders default to "right", but the input overrides them. Example: the lifespan curve shows three coloured groups with no key.
2. **No way back from the Graph editor.** `back_link_ui()` only knows the Start sub-pages, so after "Open in Graph Editor" the user has to find the module again through the Modules menu.
3. **The hand-off rebuilds the graph, and things change on the way.** Lifespan → editor: the confidence bands were on and are off, the X title "Day" becomes "Time", the title and statistics subtitle are dropped, a number-at-risk table appears, and the legend is still hidden. Changes in the editor never reach the module's Excel export or methods.
4. **The button is hard to find.** On the lifespan tab "Open in Graph Editor" sits about 3,900 px down the page, below the results.
5. **The panel label is not true.** "Adjust the graph (same options as the Graph page)" offers a subset.
6. **Raw R number format in Drosophila.** 13 places use `format.pval()` ("p = <2e-16") and write "chi^2", in plot subtitles and in the methods text. The rest of the app uses `fmt_p()` ("p < 0.0001") and χ².
7. **Copy and type.** Module card headers are in Title Case ("Lifespan / Stress Tally & Survival Models"); the default plot title is bold Title Case ("Drosophila Lifespan Survival Curve").

### Learn

- Lessons and "Ideas behind good graphs" already draw their plots in place.
- The Graph guide (61 cards) shows only the small icon. "Open with example data" leaves Learn for the Graph page, with no link back.
- Proposal: draw the selected card's example graph inside the card (one graph, drawn when the card is opened and kept, not all 61, to avoid the page-render CPU problem of 28 Nov). Keep a button to edit it in the Graph editor, with a link back to the card.

### What was changed (owner's choices, 10 Dec 2026: a panel on every graph, a back link, the graph in the Learn card)
- **Legend:** shown on the right by default in every module panel (`style_panels(module = TRUE)`).
- **Panel on every module graph.** New Shiny-free `restyle_plot()` (`R/restyle.R`) applies a panel's settings to a finished graph: titles, colours of a discrete scale, axis limits as a zoom, style, font and legend. Point size, shape and line thickness change only once those controls are moved. Added to:
  - Advanced analyses and Mouse & rat / Zebrafish (one panel for all their methods);
  - the study-design graph;
  - the power curve, which also gained Download and Pin;
  - the qPCR standard-curve and reference-gene graphs.
  - Checked on all 46 Advanced and organism example graphs.
- **Back link.** New `came_from` record in `app_server.R`. After Drosophila, enzyme kinetics, qPCR, propensity matching or a Learn card sends a graph to the Graph editor, the Data and Graph pages show "← Back to …". The link reopens the same tab, assay or card.
- **Hand-off.** "Edit in Graph editor" now sits next to Download graph. The graph's own title, subtitle and axis titles travel with it. Kaplan-Meier bands, censor marks and the risk table are carried over (`apply_spec_to_inputs` now sets `km_*`).
- **Text.**
  - The panel is called "Adjust the graph".
  - Module card headers and default graph titles are in sentence case.
  - Drosophila p values use `p_eq()` ("p < 0.0001") and χ² in subtitles and methods.
- **Learn.** Each Graph guide card draws its worked example beside the explanation (`learn_graph_example()`; drawn for the open card only, cached per graph). "Edit this graph" links back to the card.

### Follow-up (10 Dec 2026): Edit in Graph editor for Mouse & rat and Zebrafish
- Each organism result now carries `handoff`: the values the analysis used, as a Plotwise table (`an_handoff_time()`, `an_handoff_units()` in `R/animal.R`).
  - Over time (body weight % change, tumour volume, GTT/ITT, water-maze daily latency, larval locomotion): a grouped table drawn as one line per animal plus group means.
  - One value per animal or unit (rotarod, plus maze / open field, rates, per-larva measures): a column table drawn as a dot plot.
  - FET: an XY table drawn as a dose-response curve.
- The editor's grouped tables need 2+ values in every group × time cell. Time points where a group has fewer animals left (tumour end point) are left out of the editor copy only.
- The FET copy is drawn with the Graph page's 4-parameter curve. The module's LC50 comes from a binomial model, so the two curves can differ slightly.
- Advanced analyses methods have no hand-off (their graphs are model outputs, not a table layout).

## Enzyme kinetics & protein assays: audit (10 Dec 2026)

Checked in the browser at 1440 × 900 (all four tabs with their examples) and in code.

### Function and correctness
1. **No confidence intervals.** Km, Vmax, Tm, Ea and Mw are reported as estimate ± SE only (no 95% CI anywhere in `R/biochem.R`). Kinetics papers usually report 95% CIs.
2. **No units on the kinetic constants.** The substrate axis reads "Substrate (conc.)" and Km is a bare number; the module never asks for the substrate or velocity unit.
3. **The Cheng-Prusoff calculator ignores the fit.** Its Km box defaults to 25 µM while the fitted Km on the same card is 0.285. It should start from the fitted Km and its unit.
4. **"Match your columns (1 of 2 found)" on the module's own example.** The schema counts the Inhibitor column as required for every model, but only the inhibition model uses it.
5. **The protein assay graph has no Edit in Graph editor button** (progress, kinetics and biophysics have one).
6. **Labels overlap on the calibration graph** (unknown sample names) and on the Tm graph ("(Folded)", "(Unfolded)" clipped).

### Layout and navigation
7. **One example list for four tabs.** The sidebar shows "Bradford BSA standard curve" while on Kinetics or Biophysics. Choosing an example switches tabs, which is unexpected. Import and Blank template act on whichever tab is open, which the sidebar does not say.
8. **Tabs on top, unlike Drosophila and Model organisms** (an assay list in the sidebar). The sidebar description is a run-on list of methods.
9. **Kinetics tab:** "Step 1 (optional): Extract Initial Velocities (v₀) from Progress Curves" is a collapsed bar above everything. The left card has an empty column under "Kinetic model".
10. **Plot Templates** mix FPLC, UV-Vis and AlphaFold pLDDT with enzyme work; they are graph presets rather than enzyme analyses.

### Copy and type
11. Title Case tabs and labels ("Protein Assays & A280", "Normalise to Fraction Native [0..1]", "Cheng-Prusoff IC₅₀ → Kᵢ Converter").
12. Em-dash titles ("Enzyme Kinetics — Michaelis-Menten", "Melting temperature (Tm) — TgH at pH 6.0", "Residual Diagnostics — …").
13. Numbers in mixed formats: Ki 4.1667 vs 12.5000 vs 8.3333 (4 decimals, trailing zeros); "R² fit | R² = 0.9994 | RMSE = …" repeats R²; bold "fw-bold" headings.

### Enzyme kinetics: what was changed (owner: all fixes, sidebar list, templates to the gallery; 10 Dec 2026)
- **Intervals.** `bc_add_ci()` adds 95% Wald intervals (t on the residual df) to every kinetics, inhibition and Tm parameter, and to Ea and Mw. They are checked against `confint()` for the straight-line fits. The Tm label reads "Tm = 77.91 °C (95% CI 76.97 to 78.85)".
- **Units.** New "Substrate unit" and "Velocity unit" fields. The parameter table has a Unit column (K constants take the substrate unit, Vmax the velocity unit) and the axis titles carry the units. The bundled examples set mM; a blank table or an import clears the units.
- **Cheng-Prusoff.** Km follows the fitted Km. Ki is shown in the same unit, with 3 significant figures.
- **Column check.** The Inhibitor column counts only for the inhibition model, so the example reads "1 of 1 found".
- **Graphs.** The protein assay graph has "Edit in Graph editor". Unknown labels are pushed apart with a white halo. The calibration subtitle runs on two lines. The Tm state labels sit clear of the curve.
- **Layout.** Analyses are listed in the sidebar (`BC_ITEMS`: protein assay and A280, progress curves, enzyme kinetics, inhibition, Tm, Arrhenius, DLS Debye), as in Drosophila and Model organisms. Each analysis has its own example list. Import and blank table act on the analysis selected (said in the sidebar). The back link returns to the analysis.
- **Templates.** The Plot Templates tab was removed. Four of its six graphs were already in Start → Choose a plot with the same data: spectrum, dual Y, threshold line and Boltzmann curve fit. The other two are options of existing graphs: points connected by lines with distinct symbols, and bars with a connecting line.
- **Text.** Sentence-case labels; colons instead of em dashes in titles; "Fraction native".

## Start page search (10 Dec 2026)
- A search box under the Start heading lists every match while typing, grouped by kind: tests, graphs, assays, analyses, modules, lessons, graph guides, decisions and example datasets (274 items; `start_search_catalogue()` in `R/quick_jump.R`).
- The catalogue is sent once with the page and filtered in the browser; all typed words must match, and label matches rank first.
- Keys: arrows move, Enter opens, Escape clears, "/" focuses the box.
- Opening a result goes straight there (`open_search_item()` in `app_server.R`):
  - tests and graphs open with example data;
  - assays and analyses open their workspace;
  - lessons and graph guides open in Learn;
  - decisions open in a dialog;
  - example datasets load.

## Graphs with panels and the Graph editor (10 Dec 2026)
- **Problem (owner):** Drosophila → Metabolism & body weight → "Edit in Graph editor" opened the raw data on the Data page instead of the graph. The graph has panels (by sex, or by metabolite), and the Graph page could not draw panels. The same fallback hit CAFE and courtship. Sleep (DAM), development/fecundity/Smurf and crosses had no button at all.
- **Graph page: "Split into panels by the first factor (each with its own Y axis)"**:
  - for grouped dot, bar, box, violin and interaction graphs (`spec$panels`, `panel_split()` in `R/plots.R`);
  - included in the exported R script;
  - also useful on its own.
- **Drosophila:** `droso_handoff()` (`R/droso_handoff.R`) maps every graph view to a Graph page table:
  - panels by sex or metabolite → grouped table with panels;
  - values over time per vial or fly (climbing, CAFE intake, fecundity, development, DAM profiles) → one line per vial or fly;
  - eye scores → stacked percentage bars;
  - recovery and latency → cumulative incidence;
  - cross ratios → observed vs expected bars;
  - Smurf → means joined by lines;
  - the actogram and periodogram open as the daily profile, with a note;
  - the linkage map has no Graph page version and says so.
- **Error bars** are carried over as the module drew them. `apply_spec_to_inputs()` had been updating the error-bar drop-down as if it were radio buttons, so the setting never applied. Reset had the same bug.
- **qPCR:**
  - The expression graph's "Edit in Graph editor" (next to Download) now sends every gene shown, one panel each (`qpcr_handoff()`). It replaces the one-gene-at-a-time selector.
  - Values go across as log2 relative quantities (control mean = 0), so the editor's means and 95% CIs are the geometric means and CIs of the qPCR page; tested equal to the module's fold changes.
  - New Y number format "Fold change (values are log2)" labels the axis 1, 2, 4 …
  - Significance stays on the qPCR page (per-gene tests on log2 values), and a note says so.
- **Enzyme kinetics:** opening a Lineweaver-Burk or other linear view, or the Tm first derivative, now says that the Graph page draws the fitted curve instead.

## Raw DAM monitor files (17 Dec 2026)

Owner's raw TriKinetics file failed in three places: the Data page ignored it with no table chosen, with one chosen it read the first reading as headers (duplicate names, a read-only 200-row grid), and the Drosophila DAM tab found one group "Monitor" with wrong zeitgeber times.

Now:
- A monitor file is recognised on the Data page (offer to open it in Drosophila) and on every Drosophila tab; a file uploaded with no table chosen opens as a table.
- Sleep & circadian (DAM) clones ShinyR-DAM (Cichewicz & Hirsh 2018, GPL-3; engine `R/dam_sr.R`, plots `R/dam_sr_plots.R`, interface `R/app_dam.R`). Settings: LD / DD / Both, date ranges, light onset (read from the light sensor), dead-fly limit, sleep definition, monitor order, conditions over consecutive channels (names + flies each, or an editable fly table with Use). The four ShinyR-DAM data checks are listed.
- Five tabs: daily activity, activity profiles, sleep, actograms, circadian period (28 plot views), plus Plotwise's own tests. One Excel file holds every table.
- "Edit in Graph editor" works for 25 of the 28 views (per-fly values as column tables, by-day and profile views as grouped tables, periodograms as XY). Actograms and the by-day profiles stay in Adjust the graph.
- Numbers were compared with ShinyR-DAM's own output on its public sample file: daily counts, dead flies, summaries, profiles, sleep, activity bouts and all 28 periodogram peaks match exactly.
- Differences on purpose: the night/day ratio pairs each fly's own day and night (ShinyR-DAM pairs by table row); bouts are counted within each fly (ShinyR-DAM joins them across neighbouring flies: about 1% more sleep bouts there); binned SEM keeps its decimals (ShinyR-DAM rounds it). The sleep rule can be switched to Plotwise's "every minute of a 5-minute rest" rule.

### DAM page: one layout, and hand-offs that match (17 Dec 2026)

Owner feedback: the Sleep & circadian (DAM) page looked like the usual Drosophila page until a raw file was uploaded, then switched to a different, ShinyR-DAM-style page ("it looks like the setup just made this change to accommodate the request"). Also "Edit in Graph editor" opened a different graph.

- The page now has one layout always: file box in the left panel, settings, conditions, five analysis tabs, Plot picker, references. With no file it shows an upload prompt and a "Load the example" button. The old table of binned counts is gone from this page (owner chose this over keeping it). The example is a synthetic monitor (`dam_example_raws()`: made-up data, 30 flies in 3 conditions, 4 LD + 4 DD days from 12 May 2025, light on at 08:00, free-running periods 24, 22 and 26 h, two dead flies; the page labels it "Example data") and goes through the same code as an uploaded file. Other file types uploaded here get a note that raw monitor files are expected.
- Cause of the wrong graph: profiles were sent to the Graph page as "Trajectories" (every fly as a thin line, large markers, error bars) while the module drew only the mean with a shaded band. New Graph page option "Mean line with a shaded error band (no individual lines or markers)" (`rm_band`, also in saved projects and exported scripts); the hand-off sets it, uses SEM, and lets the axis pick its ticks. Hand-offs of per-fly views and periodograms also use SEM.
- Density views used to open as violin plots. They now open as the ridgeline graph with "Overlay all curves on one baseline (density plot)" switched on: overlaid curves in density units, as in the module.
