# CI smoke test: start the desktop launcher, wait for its ready line, fetch the page.
#   Rscript tools/ci_launch_test.R <private library dir>
lib <- commandArgs(trailingOnly = TRUE)[1]
log <- tempfile(fileext = ".log")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
system2(rscript, c("desktop/r/launch.R", "--app=.", paste0("--lib=", lib)), stdout = log, stderr = log, wait = FALSE)
url <- NULL
for (i in 1:120) {
  Sys.sleep(0.5)
  l <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
  h <- grep("^PLOTWISE_READY", l, value = TRUE)
  if (length(h)) { url <- sub("^PLOTWISE_READY ", "", h[1]); break }
}
cat(if (file.exists(log)) readLines(log, warn = FALSE), sep = "\n")
if (is.null(url)) stop("launcher did not report ready")
Sys.sleep(1)
page <- readLines(url, warn = FALSE)
if (!any(grepl("Plotwise", page))) stop("app page did not load")
cat("OK:", url, "\n")
