# Independent numerical audit scripts (25 Nov 2026)

Re-compute Plotwise results with established R packages; see `docs/AUDIT_2026-11-25.md`.
Run from the repository root. Reference packages (irr, DescTools, survRM2, drc, coin, flexsurv,
Exact, lomb) go in a separate library so your own R library is untouched:

```bash
mkdir -p /tmp/pw-reflib
Rscript -e 'install.packages(c("irr","DescTools","survRM2","drc","coin","flexsurv","Exact","lomb","nph"), lib = "/tmp/pw-reflib", repos = "https://cloud.r-project.org")'
REFLIB=/tmp/pw-reflib SETUP=tools/audit/setup.R OUT=/tmp/core.csv  Rscript tools/audit/verify_core.R
REFLIB=/tmp/pw-reflib SETUP=tools/audit/setup.R OUT=/tmp/core2.csv Rscript tools/audit/verify_core2.R
REFLIB=/tmp/pw-reflib OUT=/tmp/mod.csv Rscript tools/audit/verify_modules.R
```
Each prints the number of checks and any mismatches (several expected mismatches are
explained in the audit report: one-sample CI is for the difference, continuity correction,
z = 1.95996, approximate Dunnett).

## Reference packages for `tests/testthat/test-advanced.R`

The advanced analyses are compared with these packages when they are installed (otherwise the
comparisons are skipped). Install them in a separate library and point `R_LIBS` at it:

```bash
mkdir -p /tmp/pw-reflib
Rscript -e 'install.packages(c("rms","riskRegression","timeROC","logistf","dcurves","nricens","pmsampsize","TOSTER","metafor","metadat","mediation","pls","geepack","JMbayes2","BiocManager"), lib = "/tmp/pw-reflib", repos = "https://cloud.r-project.org"); .libPaths(c("/tmp/pw-reflib", .libPaths())); BiocManager::install("ropls", lib = "/tmp/pw-reflib", update = FALSE, ask = FALSE)'
R_LIBS=/tmp/pw-reflib Rscript -e "testthat::test_dir('tests/testthat', filter = 'advanced')"
```

