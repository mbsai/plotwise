# Keep logs and other files out of the user's folders while testing (CRAN policy).
Sys.setenv(PLOTWISE_LOG_DIR = file.path(tempdir(), "plotwise-logs"))
