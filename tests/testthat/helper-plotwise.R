# Load the Plotwise code when the tests run from the source tree (testthat::test_dir("tests/testthat")).
# Under R CMD check (testthat::test_check) the tests already run inside the installed package's
# namespace, so nothing is sourced.
if (!exists("run_analysis", mode = "function")) {
  for (f in list.files(file.path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)) source(f)
  options(plotwise.root = normalizePath(file.path("..", "..")))
}

# Environment for child Rscript processes started by the tests: they must see the same library
# folders as this session (CI installs packages into a private library, see build.yml).
pw_rscript_env <- function() {
  lp <- paste(.libPaths(), collapse = .Platform$path.sep)
  paste0("R_LIBS=", if (.Platform$OS.type == "windows") lp else shQuote(lp))
}
