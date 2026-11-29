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

# Oldest R that the current CRAN packages support (checked weekly by .github/workflows/r-compat.yml).
# Plotwise's dependencies (car/rstatix -> lme4, pbkrtest -> Matrix) need R 4.5+ since 2026.
MIN_R <- "4.5.0"
PKGS <- c(shiny = "1.8.0", bslib = "0.8.0", shinyjs = "2.1.0", rhandsontable = "0.3.8",
          ggplot2 = "3.5.0", scales = "1.3.0", car = "3.1-0", rstatix = "0.7.2", emmeans = "1.10.0",
          survival = "3.5-0", boot = "1.3-28", patchwork = "1.2.0", pROC = "1.18.0",
          readxl = "1.4.0", writexl = "1.4.0", jsonlite = "1.8.0", nlme = "3.1-160", MASS = "7.3-60", zip = "2.3.0",
          # optional in the R package (DESCRIPTION Suggests) but always installed for the desktop app:
          # SVG export, repelled labels, name styles, text dates
          svglite = "2.1.0", ggrepel = "0.9.3", janitor = "2.2.0", lubridate = "1.9.0",
          # advanced analyses (R/adv_*.R): lasso/elastic net, multiple imputation, GEE, Gray's test, random forests, GLMMs
          glmnet = "4.1", mice = "3.16", geepack = "1.3", cmprsk = "2.2", ranger = "0.15", lme4 = "1.1-35")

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
# Turn R's install messages into a plain explanation for the user
explain_failure <- function(p, msgs) {
  txt <- paste(msgs, collapse = " ")
  if (grepl("not available for this version of R|not available for R version|requires R \\(>=|depends on R", txt, ignore.case = TRUE))
    sprintf("The R package '%s' needs a newer version of R than %s. Please install the current R from https://cran.r-project.org and start Plotwise again.", p, getRversion())
  else if (grepl("cannot open URL|could not resolve|timed out|unable to access|download", txt, ignore.case = TRUE))
    sprintf("Could not download the R package '%s'. Check your internet connection (and any proxy or firewall) and try again.", p)
  else if (grepl("permission denied|cannot create|not writable", txt, ignore.case = TRUE))
    sprintf("Could not write the R package '%s' to %s (permission denied).", p, lib)
  else sprintf("Could not install the R package '%s'. Details: %s", p, substr(txt, 1, 300))
}

for (i in seq_along(missing)) {
  p <- missing[i]
  say("PLOTWISE_PROGRESS ", i, " ", length(missing), " ", p)
  msgs <- character()
  ok <- tryCatch(withCallingHandlers({
    utils::install.packages(p, lib = lib, type = type, dependencies = c("Depends", "Imports", "LinkingTo"),
                            quiet = TRUE)
    have_ok(p, PKGS[[p]])
  }, warning = function(w) {            # keep going after warnings, but remember them
    msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning")
  }), error = function(e) { msgs <<- c(msgs, conditionMessage(e)); FALSE })
  for (m in msgs) say("PLOTWISE_DETAIL ", gsub("[\r\n]+", " ", m))   # kept in the log for problem reports
  if (!ok) fail(explain_failure(p, msgs))
}
say("PLOTWISE_DONE")
