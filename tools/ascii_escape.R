# Make R code portable for CRAN: escape non-ASCII characters in R code (outside comments) as
# \uXXXX, and turn backquoted non-ASCII names into quoted strings where R allows them
# ($"name", "name" = value). Comments keep their characters. Re-parses every file and checks
# that each string literal still evaluates to the same text. Usage: Rscript tools/ascii_escape.R
esc <- function(s) {
  cp <- utf8ToInt(s); if (!length(cp)) return(s)
  paste(vapply(cp, function(c) if (c < 128) intToUtf8(c) else if (c <= 0xFFFF) sprintf("\\u%04x", c) else sprintf("\\U{%x}", c), ""), collapse = "")
}
str_values <- function(f) { pd <- getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8")); s <- pd$text[pd$token == "STR_CONST"]
  vapply(s, function(x) eval(parse(text = x, encoding = "UTF-8")[[1]]), "", USE.NAMES = FALSE) }
left <- character()
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  if (!any(grepl("[^\x01-\x7F]", lines, perl = TRUE))) next
  before <- str_values(f)
  pd <- getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
  com <- pd[pd$token == "COMMENT", c("line1", "col1")]
  for (i in seq_along(lines)) {
    ln <- lines[i]; if (!grepl("[^\x01-\x7F]", ln, perl = TRUE)) next
    cc <- com$col1[com$line1 == i]
    code <- if (length(cc)) substr(ln, 1, cc[1] - 1) else ln
    rest <- if (length(cc)) substr(ln, cc[1], nchar(ln)) else ""
    code <- gsub("\\$`([^`]*[^\x01-\x7F][^`]*)`", "$\"\\1\"", code, perl = TRUE)
    code <- gsub("`([^`]*[^\x01-\x7F][^`]*)`(?=\\s*=(?!=))", "\"\\1\"", code, perl = TRUE)
    if (grepl("`[^`]*[^\x01-\x7F][^`]*`", code, perl = TRUE)) left <- c(left, sprintf("%s:%d: %s", basename(f), i, trimws(code)))
    lines[i] <- paste0(esc(code), rest)
  }
  writeLines(lines, f, useBytes = TRUE)
  after <- str_values(f)
  if (!identical(sort(before[!grepl("^`", before)]), sort(after[!grepl("^`", after)])) && length(setdiff(before, after)))
    message("Changed string values in ", f, ": ", paste(utils::head(setdiff(before, after), 3), collapse = " | "))
}
if (length(left)) { cat("Backquoted non-ASCII names still to fix by hand:\n"); cat(left, sep = "\n") }
