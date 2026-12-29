<p align="center"><img src="docs/img/logo.png" alt="Plotwise: guided statistics" width="280"></p>

# Plotwise

**Guided statistics and publication graphs for lab scientists. Free, open source, no code, no AI.**

[![Release](https://img.shields.io/github/v/release/mbsai/plotwise?label=release)](https://github.com/mbsai/plotwise/releases/latest)
[![Tests](https://github.com/mbsai/plotwise/actions/workflows/tests.yml/badge.svg)](https://github.com/mbsai/plotwise/actions/workflows/tests.yml)
[![Licence: GPL-3.0-or-later](https://img.shields.io/badge/licence-GPL--3.0--or--later-blue.svg)](LICENSE)
![R >= 4.5](https://img.shields.io/badge/R-%E2%89%A5%204.5-276DC3)
![Platforms](https://img.shields.io/badge/desktop-Windows%20%7C%20macOS%20%7C%20Linux-lightgrey)
![No telemetry](https://img.shields.io/badge/telemetry-none-brightgreen)

You describe your experiment. Plotwise tells you which test fits, why, whether your data meet its
assumptions, and what the result means in plain words. Then you shape the graph by clicking it, and
export the figure with the R script that rebuilds it. R does the computing; every recommendation
comes from an explicit rule you can read in [`R/advisor.R`](R/advisor.R), with a checked citation.

**[Download](https://github.com/mbsai/plotwise/releases/latest)** · [Website and tutorials](https://mbsai.github.io/plotwise/) · [Report a problem](https://github.com/mbsai/plotwise/issues/new/choose)

![Plotwise: pick an analysis, run it, read the result](docs/img/analyse-demo.gif)

## Why Plotwise

- **It counts the right n.** It asks what one value in your table is (an animal, a dish, a
  litter) and analyses at that level, so sub-samples do not pass as independent replicates.
- **It explains instead of just computing.** Each result comes with traffic-light assumption
  checks, alternatives, a sentence for your Results section and a methods paragraph.
- **Graphs you can actually edit.** 62 publication graph types, click-to-edit, colour-blind safe
  palettes, export to PNG, TIFF, PDF or SVG at the size and dpi a journal asks for.
- **Reproducible by default.** Every analysis and graph exports a standalone R script that gives
  the same numbers. This is tested for every analysis.
- **Built for the bench.** Modules for sample size, qPCR (MIQE 2.0), enzyme kinetics, mouse,
  zebrafish and *Drosophila* assays (including TriKinetics DAM monitor files), and batch correction.
- **Private.** Your data never leave your computer. No telemetry, no account.

![Editing a clustered heatmap, then Sankey, radar, ridgeline, alluvial, actogram and PCA graphs](docs/img/graph-editing-demo.gif)

## Install

**Desktop app (no R knowledge needed).** Download the installer for Windows, macOS or Linux from
the [latest release](https://github.com/mbsai/plotwise/releases/latest). It finds or installs R and
the packages it needs, and checks once a day for updates. The installers are not code-signed, so
Windows SmartScreen or macOS Gatekeeper may warn you the first time you open the app. Download only
from this repository's releases page.

<details>
<summary><b>Step by step, including the warnings you may see</b></summary>

**Windows**
1. Download `Plotwise_<version>_x64-setup.exe` from the releases page and open it.
2. If a blue "Windows protected your PC" window appears, click **More info**, then **Run anyway**.
3. Follow the installer. On first start Plotwise installs R if it is missing, then the R packages it
   needs. This takes a few minutes and needs an internet connection.

**macOS**
1. Download `Plotwise_<version>_universal.dmg` (Apple silicon and Intel), open it and drag Plotwise to
   **Applications**.
2. Open Plotwise from Applications. macOS says it cannot check the app for malicious software and
   does not open it.
3. Open **System Settings, Privacy & Security**, scroll down to the message about Plotwise and click
   **Open Anyway**. Confirm with your password or Touch ID, then open Plotwise again. (On macOS 14 and
   earlier you can also right-click the app, choose **Open**, then **Open**.)
4. If macOS says the app is "damaged and can't be opened", open Terminal and run this once, then try
   again:

   ```bash
   xattr -dr com.apple.quarantine /Applications/Plotwise.app
   ```

**Linux**
1. Install R 4.5 or later first (from your distribution or [CRAN](https://cloud.r-project.org/bin/linux/)).
2. Then either:
   - AppImage: `chmod +x Plotwise_*.AppImage`, then run it;
   - Debian or Ubuntu: `sudo apt install ./Plotwise_*_amd64.deb`;
   - Fedora or similar: `sudo dnf install ./Plotwise-*.x86_64.rpm`.

These warnings appear because the installers are not signed with a paid developer certificate, not
because anything is wrong with the file. If you prefer, install the R package instead (below), which
needs no installer.

</details>

**R package** (needs R 4.5 or later). Until it is on CRAN, install it from a copy of this
repository and start the app with `run_app()`:

```r
install.packages(c("shiny", "bslib", "shinyjs", "rhandsontable", "ggplot2", "scales", "car",
                   "rstatix", "emmeans", "survival", "boot", "patchwork", "pROC", "readxl",
                   "writexl", "jsonlite", "nlme", "MASS", "zip", "lme4"))
install.packages("path/to/plotwise", repos = NULL, type = "source")
plotwise::run_app()
```

Optional packages (listed under `Suggests` in `DESCRIPTION`) unlock SVG export, extra label
handling, and the advanced analyses (`glmnet`, `mice`, `geepack`, `cmprsk`, `ranger`, `MatchIt`,
Bioconductor `limma`, `sva`, `edgeR`, `DESeq2`, `mixOmics` and others). Plotwise says when one is
needed; the desktop app installs the common ones.

## Quick start

1. Open Plotwise and use the search box on the Start page: type a test ("one-way ANOVA"), a graph
   ("raincloud"), an assay ("rotarod") or a lesson. Every entry opens with a built-in example.
2. **Analyze**: read the recommendation, press **Run analysis**, and read the result, the checks and
   the report sentence.
3. **Graph**: click the title, an axis, the legend or a point to edit it. **Export** gives the
   figure and the R script.
4. **Learn** has short interactive lessons on the ideas behind it: pseudoreplication, SD versus SEM,
   what a p value means, power, and more.

## What is inside

| | |
|---|---|
| **Analyses** | 49 registered tests (t tests, ANOVA and post hoc, non-parametric, repeated measures, two-way, survival, dose-response, ROC, regression, agreement, categorical), each checked against an established R package |
| **Study design engine** | Describe your study (outcome, factors, unit, repeats, batches) and Plotwise chooses the model, shows the formula, and writes the methods |
| **Advanced analyses** | 26 methods: prediction models, competing risks, mixed models, GEE, multiple imputation, propensity scores, meta-analysis, omics |
| **Graphs** | 62 types, Figure composer for multi-panel layouts, standalone `ggplot2` script export |
| **Modules** | Sample size and power, qPCR, enzyme kinetics, model organisms, batch correction |
| **Learn** | Nine interactive lessons, a card for every graph, a decision map, a glossary |

The full feature list and source layout are in [docs/FEATURES.md](docs/FEATURES.md).

## Use it from R

The advice, analyses, graphs and records the app shows are also functions (see
`vignette("plotwise")` and `help(package = "plotwise")`):

```r
library(plotwise)
tb  <- example_table("plantgrowth")          # or pw_table(your_data, "column", unit = "plant")
a   <- advise(tb, "compare")                 # recommended analysis, reasons, checks
res <- run_analysis(tb, a)                   # estimates, tests, plain-language summary
plot(res)                                    # the graph, with significance brackets
rec <- analysis_record(res, advice = a)      # Methods, Results and a reproducing R script
write_record(rec, "my_analysis")
sample_size("two_means", sd = 10, diff = 5)
```

## Correctness

- Results are compared with `oneway.test`, `kruskal.test`, `survival`, `nlme`, `lme4`, `multcomp`,
  `emmeans`, `MASS`, `rms`, `metafor` and other reference implementations in the test suite
  (about 330 test blocks and 7,000 checks).
- The sample size calculator reproduces all 46 cases of Wan Nor Arifin's calculator.
- Citations are checked against PubMed or Crossref before they enter
  [docs/REFERENCES.md](docs/REFERENCES.md). An independent numerical audit is in
  [docs/AUDIT_2026-11-25.md](docs/AUDIT_2026-11-25.md).
- Plotwise uses no AI. It suggests; you decide. Overriding a recommendation is recorded.

Run the tests from the source tree, or check the package as CRAN does:

```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

```bash
R CMD build . && R CMD check --as-cran plotwise_*.tar.gz
```

Run the app during development:

```bash
Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

## Documentation

- [docs/FEATURES.md](docs/FEATURES.md): everything Plotwise does, and the source layout
- [docs/CREDITS.md](docs/CREDITS.md): credits, adapted code and package licences
- [docs/DESIGN.md](docs/DESIGN.md): architecture and scope
- [docs/DESKTOP.md](docs/DESKTOP.md): the desktop shell, builds and updates
- [docs/EVALUATION_GUIDE.md](docs/EVALUATION_GUIDE.md): how to evaluate it, with a rubric
- [docs/UX_AUDIT_2026-12-28.md](docs/UX_AUDIT_2026-12-28.md): the latest interface audit

## Contributing and bug reports

Bug reports and ideas are welcome: open an issue, or use **Report a problem** in the app. Please do not attach unpublished data to an issue. Read
[docs/HANDOFF.md](docs/HANDOFF.md) before changing code: it lists the working rules (no AI in the
product, verified citations, every new analysis checked against an established package).

## Citing

If you use Plotwise, please cite it as:

> Mukkirla B. S. (2026). *Plotwise: guided statistics and publication graphs*, version 0.5.3.
> https://github.com/mbsai/plotwise

## Installing and updating the desktop app

Download the installer for your system from the
[Releases page](https://github.com/mbsai/plotwise/releases/latest). On Windows use the
`...-setup.exe`. Plotwise checks for a new version once a day when it starts, and asks before it
installs anything. Installing a new version over an old one keeps your settings and the R packages
already installed.

## Privacy

Plotwise does not send your data anywhere; all analyses run on your computer. The only
network requests are the ones you start (installing R and R packages from CRAN) and the daily
update check, which downloads a small file listing the latest version from GitHub.

## Acknowledgements

Plotwise stands on a lot of other people's work. Credit where it is due:

- **DAM monitor files:** the sleep, activity, actogram and periodogram analyses adapt ShinyR-DAM by
  Karol Cichewicz and Jay Hirsh (GPL-3; Cichewicz and Hirsh 2018, doi:10.1038/s42003-018-0031-9) and are
  checked against its output.
- **Sample size:** the calculators follow [Wan Nor Arifin's Sample Size Calculator](https://wnarifin.github.io/ssc_web.html).
- **Statistics and graphics:** R, shiny, ggplot2, survival, nlme, lme4, emmeans, car, rstatix and many
  more packages, each used and tested as described in [docs/CREDITS.md](docs/CREDITS.md), which also lists
  licences, colour palettes and example data.
- **Methods:** every analysis cites its source on screen and in [docs/REFERENCES.md](docs/REFERENCES.md).

## Licence

GPL-3.0-or-later. See [LICENSE](LICENSE). The DAM monitor-file analyses adapt the methods of
ShinyR-DAM (Cichewicz and Hirsh 2018, GPL-3), with credit in the code.
