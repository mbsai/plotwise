# Plotwise first-run setup ------------------------------------------------------------
# Run by the desktop shell with the user's R:
#   Rscript setup.R --lib=<private library dir> [--check-only]
#
# It checks the R version, finds which required packages are missing or too old
# (looking in the user's normal library AND Plotwise's private library), and installs
# only those into the private library, so the user's own R setup is never modified.
#
# Output is line-based so the shell can show progress:
#   PLOTWISE_STATUS <text>
#   PLOTWISE_NEED <n> <pkg1,pkg2,...>
#   PLOTWISE_PROGRESS <i> <n> <pkg>
#   PLOTWISE_DONE
#   PLOTWISE_ERROR <text>          (exit status 1)

MIN_R <- "4.2.0"
PKGS <- c(shiny = "1.8.0", bslib = "0.8.0", shinyjs = "2.1.0", rhandsontable = "0.3.8",
          ggplot2 = "3.5.0", scales = "1.3.0", car = "3.1-0", rstatix = "0.7.2", emmeans = "1.10.0",
          survival = "3.5-0", boot = "1.3-28", patchwork = "1.2.0", pROC = "1.18.0",
          readxl = "1.4.0", writexl = "1.4.0", svglite = "2.1.0", htmltools = "0.5.7", jsonlite = "1.8.0")

say <- function(...) { cat(paste0(...), "\n", sep = ""); flush.console() }
fail <- function(msg) { say("PLOTWISE_ERROR ", msg); quit(status = 1, save = "no") }

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
lib <- arg("lib")
check_only <- "--check-only" %in% args
if (is.null(lib)) fail("No --lib=<folder> given.")

if (getRversion() < MIN_R)
  fail(sprintf("R %s is installed, but Plotwise needs R %s or newer.", getRversion(), MIN_R))
say("PLOTWISE_STATUS Using R ", getRversion(), " at ", R.home())

dir.create(lib, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(lib)) fail(paste("Cannot create the package folder", lib))
.libPaths(c(lib, .libPaths()))

have_ok <- function(pkg, min) {
  v <- tryCatch(utils::packageVersion(pkg, lib.loc = .libPaths()), error = function(e) NULL)
  !is.null(v) && v >= package_version(min)
}
missing <- names(PKGS)[!vapply(names(PKGS), function(p) have_ok(p, PKGS[[p]]), logical(1))]
say("PLOTWISE_NEED ", length(missing), " ", paste(missing, collapse = ","))
if (check_only || !length(missing)) { say("PLOTWISE_DONE"); quit(status = 0, save = "no") }

# Repository: CRAN binaries on Windows/macOS; Posit Package Manager binaries on Linux
# (much faster than compiling from source) when the distribution is recognised.
repo <- "https://cloud.r-project.org"
type <- getOption("pkgType")
if (.Platform$OS.type == "unix" && Sys.info()[["sysname"]] == "Linux") {
  osr <- tryCatch(readLines("/etc/os-release"), error = function(e) character())
  codename <- sub("^VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", osr, value = TRUE))
  if (length(codename) && nzchar(codename)) {
    repo <- sprintf("https://packagemanager.posit.co/cran/__linux__/%s/latest", codename)
    # Package Manager serves binaries only when the user agent names the R version
    options(HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
                                    paste(getRversion(), R.version$platform, R.version$arch, R.version$os)))
  }
  type <- "source"
}
options(repos = c(CRAN = repo), timeout = max(600, getOption("timeout")))
# Windows and macOS users rarely have compilers: only ever install ready-built packages
if (type != "source") options(install.packages.compile.from.source = "never")
say("PLOTWISE_STATUS Installing from ", repo)

# install dependencies too; count only the top-level packages for progress
for (i in seq_along(missing)) {
  p <- missing[i]
  say("PLOTWISE_PROGRESS ", i, " ", length(missing), " ", p)
  ok <- tryCatch({
    utils::install.packages(p, lib = lib, type = type, dependencies = c("Depends", "Imports", "LinkingTo"),
                            quiet = TRUE)
    have_ok(p, PKGS[[p]])
  }, error = function(e) FALSE, warning = function(w) have_ok(p, PKGS[[p]]))
  if (!ok) fail(sprintf("Could not install the R package '%s'. Check your internet connection and try again.", p))
}
say("PLOTWISE_DONE")
