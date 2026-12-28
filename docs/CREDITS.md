# Credits and third-party software

Plotwise is GPL-3.0-or-later. This file lists the work it builds on. Citations for statistical
methods are in [REFERENCES.md](REFERENCES.md) and on screen next to each analysis.

## Code adapted from other projects

| Part | Source | Licence | Where |
|---|---|---|---|
| DAM monitor-file analyses (sleep, activity, actograms, periodograms, ShinyR-DAM settings and tables) | **ShinyR-DAM** v3.0, Karol Cichewicz and Jay Hirsh, University of Virginia. Cichewicz K, Hirsh J (2018) *Commun Biol* 1:218, doi:10.1038/s42003-018-0031-9 | GPL-3 | `R/dam_sr.R`, `R/app_dam.R`, `R/dam_sr_plots.R`; checked against its own output on its sample file. Both authors are listed as `ctb`/`cph` in `DESCRIPTION` |

## Calculators and tools Plotwise follows or is checked against

| Part | Source |
|---|---|
| Sample size and power (same formulas, rounding and dropout handling; all 46 cross-check cases reproduce its output) | **Sample Size Calculator** by Wan Nor Arifin, https://wnarifin.github.io/ssc_web.html, which implements the methods of the papers cited for each design (see `R/power.R`). Two designs it does not cover (3+ group ANOVA, log-rank) are added separately and labelled |
| Batch correction (ComBat, linear model) | Own base-R code, tested to match `sva::ComBat` and `limma::removeBatchEffect` |
| Propensity score matching | Own code, tested to match `MatchIt` (nearest and optimal) |
| qPCR | MIQE 2.0 (Bustin et al.), geNorm (Vandesompele et al. 2002), Pfaffl (2001) |
| Advanced analyses | Own code or thin wrappers, each tested against the reference package: `rms`, `MASS`, `glmnet`, `riskRegression`, `logistf`, `dcurves`, `nricens`, `pmsampsize`, `survival`, `cmprsk`, `timeROC`, `lme4`, `geepack`, `mice`, `sandwich`, `TOSTER`, `metafor`, `mediation`, `pls`, `ropls` |
| Numerical audit | `docs/AUDIT_2026-11-25.md` lists every comparison |

## Methods and conventions

Method sources (Wang and Allison, Sokolove and Bushell, Lomb-Scargle, SuperPlots by Lord et al.
2020, Hurlbert, Lazic, and others) are cited where they are used. Plotwise conventions that are
not from a source (for example 1 month = 30.4375 days) are labelled as conventions.

## Colour palettes

- *Colour-blind safe (Okabe-Ito)*: the palette of Okabe and Ito; see also Wong B (2011) Points of
  view: Color blindness. *Nature Methods* 8:441, doi:10.1038/nmeth.1618.
- *Pastel* and *Bold* use the same colours as the ColorBrewer Set2 and Set1 palettes (Cynthia
  Brewer, Apache-2.0). *Science (AAAS)* uses the same colours as the AAAS palette of `ggsci`.
  *Viridis* is `grDevices::hcl.colors("viridis")`.

## Example data

Built-in examples are either datasets that ship with R or its packages (source and licence noted
with each example in the app) or simulated data labelled as such. No example comes from a
user's data.

## Runtime packages (not bundled; installed from CRAN or Bioconductor on the user's machine)

| Licence | Packages |
|---|---|
| GPL-3 or compatible | shiny, ranger, rmarkdown, pROC, ggrepel, and the many GPL (>= 2) packages below |
| GPL (>= 2) | car, cmprsk, edgeR, htmltools, limma, lme4, lmerTest, lubridate, MatchIt, metafor, metadat, mice, mixOmics, nlme, pbkrtest, pec, prodlim, riskRegression, rms, svglite, timeROC |
| GPL-2 or GPL-3 | emmeans, MASS, sandwich, png, jpeg, tiff |
| MIT, BSD, Artistic | bslib, callr, ggplot2, htmlwidgets, janitor, jsonlite, magick, optmatch, patchwork, readxl, rhandsontable, scales, shinyjs, stringr, testthat, writexl, zip, sva |
| LGPL | survival, DESeq2 |
| GPL-2 only | **clue, glmnet, rstatix** |

The GPL-2-only packages are not bundled or linked into Plotwise's own files: Plotwise calls them
at run time after the user (or the desktop installer, on the user's computer) installs them from
CRAN. `glmnet` is optional. If you redistribute Plotwise together with these packages, check
the licence terms for the combination.

Licences above were read from the installed packages' `DESCRIPTION` on 28 Dec 2026. Packages
listed in `DESCRIPTION` that were not installed on that machine (for example `geepack`, `pls`,
`ropls`, `TOSTER`, `pwr`, `nph`) were not checked.

## Front-end and desktop

- Bootstrap 5 and Font Awesome icons (through `bslib` and `shiny`); Handsontable (through
  `rhandsontable`).
- The desktop shell uses Tauri 2 (MIT or Apache-2.0) and its updater plugin.
- R itself is GPL-2 or GPL-3 and is installed from CRAN, not bundled.
