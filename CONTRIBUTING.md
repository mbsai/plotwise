# Contributing to Plotwise

Thank you for helping. Bug reports, wrong or unclear results, documentation fixes and ideas are
all useful.

## Reporting a problem

Open an issue and use the template. Please include the Plotwise version (shown in the app and on
the release page), your system, what you did and what you expected. A small example table is
best. **Do not attach unpublished, clinical or otherwise private data.** Make a tiny example with
invented numbers instead. You can also use **Report a problem** inside the app.

## Changing the code

Read [docs/HANDOFF.md](docs/HANDOFF.md) first. The rules that matter most:

- **No AI in the product.** Every recommendation comes from an explicit rule with a cited source.
- **Verify every citation** against PubMed, Crossref or the journal page. Do not write DOIs or page
  numbers from memory.
- **Check new statistics against an established R implementation** in the tests. The engine
  (`R/`, without the `app_*.R` files) stays free of Shiny.
- New dependencies need a reason. Keep `DESCRIPTION`, `desktop/r/setup.R` and the README install
  list in sync.
- Plain, short sentences. British spelling in the app ("colour", "normalise").

Run the tests before opening a pull request:

```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

For a package check as CRAN does it, build and check on a normal disk (an exFAT drive adds `._`
files that cause warnings):

```bash
R CMD build . && R CMD check --as-cran plotwise_*.tar.gz
```

## Licence

By contributing you agree that your contribution is released under GPL-3.0-or-later, like the
rest of Plotwise.
