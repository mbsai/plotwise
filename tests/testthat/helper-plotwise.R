# Load the Plotwise code when the tests run from the source tree (testthat::test_dir("tests/testthat")).
# Under R CMD check (testthat::test_check) the tests already run inside the installed package's
# namespace, so nothing is sourced.
if (!exists("run_analysis", mode = "function")) {
  for (f in list.files(file.path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)) source(f)
  options(plotwise.root = normalizePath(file.path("..", "..")))
}

# Child Rscript processes started by the tests must see the same library folders as this session
# (CI installs packages into a private library, see build.yml). They inherit this variable.
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
