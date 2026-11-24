# Regenerates docs/REFERENCES.md from R/references.R (run from the project root):
#   Rscript tools/build_references.R
for (f in list.files("R", full.names = TRUE)) source(f)
lab <- function(k) vapply(k, function(x) TESTS[[x]]$label, "")
out <- c("# References", "",
  "_Generated from `R/references.R` by `tools/build_references.R`. Edit that file, not this one._", "",
  "Plotwise's test-choice rules, explanations and thresholds follow standard textbooks of medical and",
  "biological statistics, and each analysis cites its original method paper. The app shows the same",
  "references under **Method & references** on every result, on the Sample size page and on the Learn page.", "",
  "## Core textbooks", "",
  paste0("- ", cite(c("motulsky_ib", "altman_psmr", "kirkwood", "maxwell", "collett", "motulsky_fit", "cohen1988", "hosmer", "harrell2015"))), "",
  "## Test-choice rules (the advisor)", "", paste0("- ", cite(ADVISOR_REFS)), "",
  "## References for each analysis", "",
  unlist(lapply(names(TEST_REFS), function(t) c(paste0("**", lab(t), "**"), "", paste0("- ", cite(TEST_REFS[[t]])), ""))),
  "## Specialised modules", "",
  unlist(lapply(names(MODULE_REFS), function(m) c(paste0("**", m, "**"), "", paste0("- ", cite(MODULE_REFS[[m]])), ""))),
  "## Sample size & power", "",
  "Calculators follow Arifin's Sample Size Calculator (web); the original method for each design is cited below it.", "",
  paste0("- ", cite("arifin_ssc")), "",
  unlist(lapply(names(SS_DESIGNS), function(d) c(paste0("**", SS_DESIGNS[[d]]$label, "**", if (is.null(SS_DESIGNS[[d]]$page)) " (not in Arifin's calculator)" else ""), "",
                                                  paste0("- ", cite(SS_DESIGNS[[d]]$refs)), ""))),
  "## Learn page (lessons)", "",
  unlist(lapply(names(LESSONS), function(l) c(paste0("**", LESSONS[[l]]$title, "**"), "", paste0("- ", cite(LESSONS[[l]]$refs)), ""))),
  "## Learn page (glossary)", "",
  unlist(lapply(names(GLOSSARY_REFS), function(g) c(paste0("**", g, "**"), "", paste0("- ", cite(GLOSSARY_REFS[[g]])), ""))),
  "## Thresholds and rules of thumb", "",
  "'Plotwise convention' marks pragmatic defaults that have no single authoritative source.", "",
  "| Rule | Source |", "|---|---|", paste0("| ", RULES_OF_THUMB$Rule, " | ", RULES_OF_THUMB$Source, " |"), "",
  "## Example datasets", "",
  "The examples on the Start page are real, published data that ship with R (packages datasets, MASS, survival).", "",
  unlist(lapply(EXAMPLES, function(e) c(paste0("**", e$label, "** (", e$field, ")"), "", paste0("- ", e$source), ""))),
  paste0("**", PSM_EXAMPLE_INFO$label, "** (propensity score matching)"), "", paste0("- ", PSM_EXAMPLE_INFO$source), "",
  "The qPCR and batch-correction modules use simulated teaching data (clearly labelled in the app):", "",
  paste0("- **", QPCR_EXAMPLE_INFO$label, "**: ", QPCR_EXAMPLE_INFO$source),
  paste0("- **", BATCH_EXAMPLE_INFO$label, "**: ", BATCH_EXAMPLE_INFO$source), "",
  "## Software", "", paste0("- ", cite(c("r_core", "survival_pkg", "emmeans", "proc", "janitor"))), "")
writeLines(out, "docs/REFERENCES.md")
cat("wrote docs/REFERENCES.md\n")
