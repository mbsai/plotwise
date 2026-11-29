messy <- function() data.frame(
  `Sample  ID ` = c("1", "2", "2", "", "3", "4"), `Weight (g)` = c(" 10", "11 ", "11 ", "", "-99", "12"),
  Site = c("North", "", "", "", "South", ""), Empty = rep("", 6), Lab = rep("L1", 6),
  Date = c("44927", "44928", "44928", "", "44930", "44931"), Sex = c("Male", "male ", "male ", "", "MALE", "Female"),
  check.names = FALSE, stringsAsFactors = FALSE)

test_that("the scan finds what each cleaning step would change", {
  sc <- clean_scan(messy())
  expect_equal(sc$empty_cols, "Empty"); expect_equal(sc$constant, c("Empty", "Lab")[c("Empty", "Lab") %in% sc$constant])
  expect_true("Lab" %in% sc$constant); expect_equal(sc$names_messy, 1)
  expect_true("Sex" %in% names(sc$categories)); expect_true("Date" %in% sc$excel_dates)
  expect_equal(sc$dup_rows, 1); expect_true("-99" %in% unlist(sc$codes))
})

test_that("each cleaning step does what it says and logs it", {
  d <- messy()
  r <- clean_step(d, list(step = "empty")); expect_false("Empty" %in% names(r$data)); expect_equal(nrow(r$data), 6)
  r <- clean_step(d, list(step = "names", style = "tidy")); expect_equal(names(r$data)[1:2], c("Sample ID", "Weight (g)"))
  r <- clean_step(d, list(step = "names", style = "snake")); expect_equal(names(r$data)[1:2], c("sample_id", "weight_g"))
  r <- clean_step(d, list(step = "squish")); expect_equal(r$data$Sex[2], "male"); expect_equal(r$log$Cells, 5)
  r <- clean_step(clean_step(d, list(step = "squish"))$data, list(step = "categories", columns = "Sex"))
  expect_setequal(unique(stats::na.omit(r$data$Sex[r$data$Sex != ""])), c("male", "Female"))
  r <- clean_step(d, list(step = "fill_down", columns = "Site")); expect_equal(r$data$Site, c("North", "North", "North", "North", "South", "South"))
  r <- clean_step(d, list(step = "excel_dates", columns = "Date")); expect_equal(r$data$Date[1], "2023-01-01")
  r <- clean_step(d, list(step = "na_codes", codes = "-99", columns = "Weight (g)")); expect_true(is.na(r$data$`Weight (g)`[5])); expect_equal(r$log$Cells, 1)
  r <- clean_step(d, list(step = "dupes")); expect_equal(nrow(r$data), 5)
  r <- clean_step(d, list(step = "dupes", columns = "Sample  ID ")); expect_equal(nrow(r$data), 5)
  r <- clean_step(d, list(step = "constant")); expect_false(any(c("Lab", "Empty") %in% names(r$data)))
  r <- clean_step(d, list(step = "drop_na", columns = "Site")); expect_equal(nrow(r$data), 2)
  expect_equal(nrow(category_merges(c("a", "A", "a", "b"))), 1)
  expect_equal(category_merges(c("a", "A", "a", "b"))$to, "a")
  expect_equal(unique(category_merges(c("MALE", "MALE", "male", "Male"), "sentence")$to), "Male")
  expect_setequal(category_merges(c("MALE", "MALE", "male", "Male"), "sentence")$from, c("MALE", "male"))
  expect_equal(unique(category_merges(c("MALE", "male", "Male"))$to), "Male")             # tie: the Capitalised spelling
})

test_that("the cleaning script reproduces the cleaned table exactly", {
  d <- messy(); d$N <- c(1.5, 2, 2, NA, 3, 1 / 3)
  steps <- list(list(step = "empty"), list(step = "names", style = "title"), list(step = "squish"), list(step = "categories", columns = "Sex"),
                list(step = "fill_down", columns = "Site"), list(step = "excel_dates", columns = "Date"), list(step = "na_codes", codes = "-99"),
                list(step = "dupes"), list(step = "constant"), list(step = "drop_na", columns = "Sex"))
  cur <- d; code <- character()
  for (st in steps) { r <- clean_step(cur, st); cur <- r$data; code <- c(code, r$code) }
  f <- tempfile(fileext = ".R"); writeLines(cleaning_script(d, code), f)
  e <- new.env(); utils::capture.output(sys.source(f, envir = e))
  expect_identical(e$d, cur)
})

test_that("cleaning shows up in the analysis record", {
  tb <- sample_table("column")
  tb$prep_log <- clean_step(messy(), list(step = "empty"))$log
  rec <- analysis_record(tb, "anova", list(alpha = 0.05), run_analysis(tb, "anova"))
  expect_true(any(rec$trail$Step == "Data preparation" & grepl("Empty rows and columns removed", rec$trail$Detail)))
  expect_false("janitor" %in% rec$versions$Software)             # base R since 0.3.0 (package conversion)
  skip_if_not_installed("janitor")
  tb$prep_log <- clean_step(messy(), list(step = "names", style = "snake"))$log
  rec2 <- analysis_record(tb, "anova", list(alpha = 0.05), run_analysis(tb, "anova"))
  expect_true("janitor" %in% rec2$versions$Software)
})

test_that("free text keeps line breaks; scripts survive ')---' and Windows line endings in the data", {
  notes <- c("Chest pain (CAD)---see ECG\r\nStent  placed\r\n", "Follow up   in 1 month\r\nAspirin", "Normal\r\nNo  events", NA)
  d <- data.frame(ID = 1:4, Notes = rep(notes, length.out = 4), Date = c("12-Sep-23", "01-Jan-16", "05-Mar-20", "30-Jun-19"), stringsAsFactors = FALSE)
  d$Notes <- paste(d$Notes, strrep("x", 50))                       # long enough to count as free text
  expect_true(is_free_text(d$Notes)); expect_false(is_category_text(d$Notes))
  r <- clean_step(d, list(step = "squish")); expect_true(all(grepl("\n", r$data$Notes[1:3]))); expect_false(any(grepl("\r|  ", r$data$Notes)))
  sc <- clean_scan(d); expect_equal(sc$text_dates, "Date"); expect_false("Notes" %in% sc$blanks_below); expect_false("Notes" %in% names(sc$categories))
  r2 <- clean_step(r$data, list(step = "text_dates", columns = "Date", order = "dmy")); expect_equal(r2$data$Date, c("2023-09-12", "2016-01-01", "2020-03-05", "2019-06-30"))
  f <- tempfile(fileext = ".R"); writeLines(cleaning_script(d, c(r$code, r2$code)), f)
  e <- new.env(); utils::capture.output(sys.source(f, envir = e)); expect_identical(e$d, r2$data)
  f0 <- tempfile(fileext = ".R"); writeLines(cleaning_script(d, character()), f0)
  e0 <- new.env(); utils::capture.output(sys.source(f0, envir = e0)); expect_identical(e0$d, d)
  expect_equal(eval(parse(text = raw_string("a)---\"b"))), "a)---\"b")
  expect_null(parse_dates(c(strrep("long text ", 20), "x"))); expect_equal(format(parse_dates(c("12-Sep-23", "01-Jan-16")), "%Y"), c("2023", "2016"))
})
