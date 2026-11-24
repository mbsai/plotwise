# Instructions for AI coding agents working on Plotwise

Start by reading **`docs/HANDOFF.md`**: project state, working rules, how to run and test,
decisions, next steps and the progress log. It is the single source of truth.

Essential rules (details in `docs/HANDOFF.md` section 2):
- Do not commit, push or tag until the owner asks. Build, test, report, then wait.
- No AI in the product; all guidance is explicit, cited rules.
- Verify every citation against its source; never write DOIs or page numbers from memory.
- Never copy the owner's test data (clinical, qPCR, metabolomics files in `~/Downloads`) into
  the repo or send it to any online service; report only aggregates.
- Do not invent the author/email in `DESCRIPTION`; ask.
- Keep `docs/IMPLEMENTATION_BRIEF.md` untracked.
- External exFAT drive: delete `._*` files before tests/commits
  (`find . -name '._*' -not -path './desktop/node_modules/*' -delete`).
- Engine stays Shiny-free and unit-tested; check new results against established R packages.

Run tests: `Rscript -e "testthat::test_dir('tests/testthat')"`.
Run the app: `Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"`.

When you finish a session: update the snapshot in `docs/HANDOFF.md` section 1 and append an
entry to its progress log (section 10).
