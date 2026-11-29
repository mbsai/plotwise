# Cropping uploaded figure images (R/composer.R) and converting time units (R/timeunits.R).

test_that("crop_raster cuts the requested fractions from each edge", {
  img <- array(seq_len(100 * 50 * 3) / (100 * 50 * 3), dim = c(100, 50, 3))   # 100 rows x 50 columns
  expect_identical(crop_raster(img, c(0, 0, 0, 0)), img)
  cr <- crop_raster(img, c(0.1, 0.2, 0.25, 0))
  expect_identical(dim(cr), c(75L, 35L, 3L))
  expect_identical(cr[1, 1, 1], img[26, 6, 1])
  expect_identical(dim(crop_raster(img, c(0.9, 0.9, 0, 0))), c(100L, 6L, 3L))    # capped at 45% per edge (22 of 50 each)
  r <- as.raster(matrix("#FFFFFF", 20, 10)); expect_identical(dim(crop_raster(r, c(0, 0, 0.5, 0)))[1], 11L)
})

test_that("white margins are found for trimming", {
  img <- array(1, dim = c(40, 60, 3)); img[11:30, 16:45, ] <- 0.2          # dark block with white margins
  b <- image_trim_bounds(img)
  expect_equal(b, c(15 / 60, 15 / 60, 10 / 40, 10 / 40))
  expect_identical(dim(crop_raster(img, b))[1:2], c(20L, 30L))
  expect_identical(image_trim_bounds(array(1, c(5, 5, 3))), c(0, 0, 0, 0))   # all white: nothing to trim
  rgba <- array(0, dim = c(10, 10, 4)); rgba[3:8, 3:8, 1:3] <- 0.2; rgba[3:8, 3:8, 4] <- 1   # transparent border
  expect_equal(image_trim_bounds(rgba), c(0.2, 0.2, 0.2, 0.2))
})

test_that("uploaded images keep their crop, also through a saved project", {
  skip_if_not_installed("png")
  f <- tempfile(fileext = ".png"); img <- array(1, dim = c(40, 60, 3)); img[11:30, 16:45, 1] <- 0
  png::writePNG(img, f)
  pn <- composer_image_panel(f, "Gel", crop = c(0.25, 0.25, 0.25, 0.25))
  expect_identical(pn$image$crop, c(0.25, 0.25, 0.25, 0.25))
  expect_s3_class(pn$plot, "ggplot")
  out <- tempfile(fileext = ".plotwise")
  save_plotwise_project(out, list(panels = list(pn)))
  st <- load_plotwise_project(out)
  expect_length(st$panels, 1)
  expect_identical(st$panels[[1]]$source, "upload")
  expect_equal(st$panels[[1]]$image$crop, c(0.25, 0.25, 0.25, 0.25))
  expect_true(file.exists(st$panels[[1]]$image$path))
})

test_that("time units are guessed from names and converted with stated conventions", {
  expect_identical(unname(sapply(c("Days", "Time (days)", "Survival_months", "Age_wk", "hpf", "Latency (s)", "Follow-up"), guess_time_unit)),
                   c("days", "days", "months", "weeks", "hours", "seconds", NA))
  expect_equal(convert_time_values(365.25, "days", "years"), 1)
  expect_equal(convert_time_values(30.4375, "days", "months"), 1)
  expect_equal(convert_time_values(2, "weeks", "days"), 14)
  expect_equal(convert_time_values(90, "minutes", "hours"), 1.5)
  expect_identical(time_col_name("Days", "days", "months"), "Months")
  expect_identical(time_col_name("Time (days)", "days", "years"), "Time (years)")
  expect_identical(time_col_name("Follow-up", "days", "months"), "Follow-up (months)")
})

test_that("time columns are found and converted in place or into a new column", {
  sv <- example_table("lung"); expect_true(names(sv$data)[1] %in% time_like_cols(sv))
  expect_false(time_convert_can_add(sv))
  r <- convert_time_column(sv$data, names(sv$data)[1], "days", "months", "replace")
  expect_identical(names(r$data)[1], "Months"); expect_identical(ncol(r$data), ncol(sv$data))
  expect_equal(r$data[[1]], sv$data[[1]] / 30.4375)
  ds <- example_table("lung_cox"); expect_true(time_convert_can_add(ds))
  a <- convert_time_column(ds$data, "Days", "days", "years", "add")
  expect_identical(names(a$data)[1:2], c("Days", "Years")); expect_equal(a$data$Years, ds$data$Days / 365.25)
  expect_match(a$log$Change, "365.25 days")
  # the generated code repeats the change exactly
  for (m in c("add", "replace")) {
    x <- convert_time_column(ds$data, "Days", "days", "months", m)
    d <- ds$data; eval(parse(text = x$code))
    expect_equal(d, x$data, ignore_attr = TRUE, info = m)
  }
  # as a cleaning step
  cs <- clean_step(ds$data, list(step = "time_units", columns = "Days", from = "days", to = "weeks", mode = "add"))
  expect_equal(cs$data[["Weeks"]], ds$data$Days / 7)
  expect_error(convert_time_column(ds$data, "Days", "days", "days"), "different unit")
})
