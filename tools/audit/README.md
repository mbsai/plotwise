# Independent numerical audit scripts (25 Nov 2026)

Re-compute Plotwise results with established R packages; see `docs/AUDIT_2026-11-25.md`.
Run from the repository root. Reference packages (irr, DescTools, survRM2, drc, coin, flexsurv,
Exact, lomb) go in a separate library so your own R library is untouched:

```bash
mkdir -p /tmp/pw-reflib
Rscript -e 'install.packages(c("irr","DescTools","survRM2","drc","coin","flexsurv","Exact","lomb"), lib = "/tmp/pw-reflib", repos = "https://cloud.r-project.org")'
REFLIB=/tmp/pw-reflib SETUP=tools/audit/setup.R OUT=/tmp/core.csv  Rscript tools/audit/verify_core.R
REFLIB=/tmp/pw-reflib SETUP=tools/audit/setup.R OUT=/tmp/core2.csv Rscript tools/audit/verify_core2.R
REFLIB=/tmp/pw-reflib OUT=/tmp/mod.csv Rscript tools/audit/verify_modules.R
```
Each prints the number of checks and any mismatches (several expected mismatches are
explained in the audit report: one-sample CI is for the difference, continuity correction,
z = 1.95996, approximate Dunnett).
