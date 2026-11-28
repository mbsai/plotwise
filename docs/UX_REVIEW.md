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
