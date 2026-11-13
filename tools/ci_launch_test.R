# CI smoke test: start the desktop launcher on a fixed port and fetch the app page.
#   Rscript tools/ci_launch_test.R <private library dir>
# (We poll the page instead of reading the launcher's log, because Windows keeps the log
# file locked while the launcher is writing to it.)
lib <- commandArgs(trailingOnly = TRUE)[1]
port <- 39871L
url <- sprintf("http://127.0.0.1:%d", port)
log <- tempfile(fileext = ".log")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
system2(rscript, c("desktop/r/launch.R", "--app=.", paste0("--lib=", lib), paste0("--port=", port)),
        stdout = log, stderr = log, wait = FALSE)
page <- NULL
for (i in 1:120) {
  Sys.sleep(0.5)
  page <- tryCatch(suppressWarnings(readLines(url, warn = FALSE)), error = function(e) NULL)
  if (!is.null(page)) break
}
if (is.null(page)) {
  cat(tryCatch(readLines(log, warn = FALSE), error = function(e) "(log not readable)"), sep = "\n")
  stop("the app did not start")
}
if (!any(grepl("Plotwise", page))) stop("app page did not load")
cat("OK:", url, "\n")
