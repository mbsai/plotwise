# Logging & problem reports ---------------------------------------------------------
# Plotwise keeps a plain-text log of what happened (not of the user's data) so testers
# can send it when something goes wrong.
#
# Privacy rules (shown to users on the Report dialog):
#   - never log data values, column contents or file names
#   - log only: app/R/OS versions, which screen/test/graph type was used, table type
#     and size, error messages and where they happened
#
# Log folder: $PLOTWISE_LOG_DIR (set by the desktop shell) or the per-user data folder
# from tools::R_user_dir("plotwise", "data")/logs. One file per day, kept for 30 days.

# Where problem reports are emailed. Set PLOTWISE_SUPPORT_EMAIL (e.g. in the desktop
# build) or change the default here before sending builds to testers.
PW_SUPPORT_EMAIL_DEFAULT <- "mbsai.research@gmail.com"
pw_support_email <- function() {
  e <- Sys.getenv("PLOTWISE_SUPPORT_EMAIL", "")
  if (nzchar(e)) e else PW_SUPPORT_EMAIL_DEFAULT
}

pw_log_dir <- function() {
  d <- Sys.getenv("PLOTWISE_LOG_DIR", "")
  if (!nzchar(d)) d <- file.path(tools::R_user_dir("plotwise", "data"), "logs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}
pw_log_file <- function() file.path(pw_log_dir(), sprintf("plotwise-r-%s.log", format(Sys.Date())))

pw_version <- function() {
  if (identical(environmentName(topenv(environment(pw_version))), "plotwise")) return(as.character(utils::packageVersion("plotwise")))
  f <- file.path(getOption("plotwise.root", "."), "DESCRIPTION")
  v <- if (file.exists(f)) tryCatch(read.dcf(f, fields = "Version")[1, 1], error = function(e) NA) else NA
  if (is.na(v)) "dev" else unname(v)
}

# Write one log line: time, level, session, event, details (key=value pairs)
pw_log <- function(level = "INFO", event, ..., session_id = getOption("plotwise.session_id", "-")) {
  det <- list(...)
  det <- det[!vapply(det, is.null, logical(1))]
  kv <- if (length(det)) paste(sprintf("%s=%s", names(det),
            vapply(det, function(x) gsub("[\r\n]+", " | ", paste(format(x), collapse = ",")), "")), collapse = " ") else ""
  line <- sprintf("%s [%s] session=%s %s %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), level, session_id, event, kv)
  tryCatch(cat(line, "\n", file = pw_log_file(), append = TRUE, sep = ""), error = function(e) NULL)
  invisible(line)
}

# Log an error/condition with its call stack (function names only, no data)
pw_log_error <- function(e, where, ...) {
  calls <- tryCatch({
    sc <- sys.calls()
    fn <- vapply(sc, function(cl) { f <- cl[[1]]; if (is.name(f)) as.character(f) else paste(deparse(f, nlines = 1), collapse = "") }, "")
    fn <- fn[!fn %in% c("tryCatch", "tryCatchList", "tryCatchOne", "doTryCatch", "withCallingHandlers", "withVisible", "<Anonymous>", "FUN", "lapply", "do.call")]
    paste(utils::tail(unique(fn), 12), collapse = " > ")
  }, error = function(x) "")
  call <- tryCatch(paste(deparse(conditionCall(e), nlines = 1), collapse = ""), error = function(x) "")
  pw_log("ERROR", where, message = conditionMessage(e), call = call, stack = calls, ...)
}

# One-time header with system information (no personal data)
pw_log_session_start <- function() {
  sid <- paste0(format(Sys.time(), "%H%M%S"), "-", sprintf("%04d", sample.int(9999, 1)))
  options(plotwise.session_id = sid)
  pk <- c("shiny", "bslib", "ggplot2", "rhandsontable", "rstatix", "survival", "pROC", "boot", "emmeans")
  ver <- vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "missing"), "")
  pw_log("INFO", "session_start", app = pw_version(), R = as.character(getRversion()),
         os = paste(Sys.info()[["sysname"]], Sys.info()[["release"]], Sys.info()[["machine"]]),
         locale = Sys.getlocale("LC_COLLATE"), packages = paste(sprintf("%s %s", pk, ver), collapse = "; "))
  pw_log_cleanup()
  sid
}

pw_log_cleanup <- function(keep_days = 30) {
  f <- list.files(pw_log_dir(), pattern = "^plotwise-.*\\.log$", full.names = TRUE)
  old <- f[file.info(f)$mtime < Sys.time() - keep_days * 86400]
  if (length(old)) unlink(old)
}

# Describe a table without revealing its contents
pw_table_shape <- function(tbl) {
  if (is.null(tbl)) return("none")
  sprintf("%s %dx%d%s", tbl$type, nrow(tbl$data), ncol(tbl$data), if (isTRUE(tbl$paired)) " paired" else "")
}

# Build a problem report: system info + recent logs (R and desktop shell) + the
# user's description. Returns the path of the written text file.
pw_make_report <- function(description = "", out_dir = NULL, days = 7) {
  if (is.null(out_dir)) {
    home <- path.expand("~")
    out_dir <- if (dir.exists(file.path(home, "Desktop"))) file.path(home, "Desktop") else home
  }
  stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  out <- file.path(out_dir, sprintf("plotwise-problem-report-%s.txt", stamp))
  logs <- list.files(pw_log_dir(), pattern = "^plotwise-.*\\.log$", full.names = TRUE)
  logs <- logs[file.info(logs)$mtime >= Sys.time() - days * 86400]
  logs <- logs[order(file.info(logs)$mtime)]
  body <- c(
    "PLOTWISE PROBLEM REPORT",
    sprintf("Created: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    sprintf("App version: %s", pw_version()),
    sprintf("R: %s (%s)", getRversion(), R.version$platform),
    sprintf("OS: %s %s %s", Sys.info()[["sysname"]], Sys.info()[["release"]], Sys.info()[["machine"]]),
    "",
    "WHAT THE USER WAS DOING",
    if (nzchar(trimws(description))) description else "(not described)",
    "",
    "LOGS (no data values or file names are recorded)",
    unlist(lapply(logs, function(f) c(sprintf("----- %s -----", basename(f)), utils::tail(readLines(f, warn = FALSE), 1500))))
  )
  writeLines(body, out)
  pw_log("INFO", "report_created", file = basename(out))
  out
}

# mailto: link with subject and a short body (attachments can't be added by a link)
pw_mailto <- function(report_path, description = "") {
  subj <- sprintf("Plotwise problem report (%s, %s)", pw_version(), Sys.info()[["sysname"]])
  last_err <- tryCatch(utils::tail(grep("\\[ERROR\\]", readLines(pw_log_file(), warn = FALSE), value = TRUE), 1), error = function(e) character())
  body <- paste0(
    "Hello,\n\nPlotwise had a problem. Please find the report attached.\n\n",
    "IMPORTANT: attach this file before sending:\n", report_path, "\n\n",
    if (nzchar(trimws(description))) paste0("What I was doing:\n", substr(description, 1, 600), "\n\n") else "",
    if (length(last_err)) paste0("Last error:\n", substr(last_err, 1, 400), "\n") else "")
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  sprintf("mailto:%s?subject=%s&body=%s", pw_support_email(), enc(subj), enc(body))
}

# Open a URL or folder with the operating system (mail client, Finder/Explorer)
pw_open <- function(target) {
  tryCatch({
    sys <- Sys.info()[["sysname"]]
    if (sys == "Darwin") system2("open", shQuote(target), wait = FALSE)
    else if (sys == "Windows") shell.exec(target)
    else system2("xdg-open", shQuote(target), wait = FALSE, stdout = FALSE, stderr = FALSE)
    TRUE
  }, error = function(e) FALSE)
}
