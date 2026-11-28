for (f in list.files(file.path("..", "..", "R"), full.names = TRUE, pattern = "[.]R$")) if (!startsWith(basename(f), "._")) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("every lesson is complete: content, quiz, sources and a working link", {
  for (id in names(LESSONS)) {
    L <- LESSONS[[id]]
    for (k in c("title", "idea", "body", "demo_note", "controls", "mistake", "plotwise", "quiz", "refs", "try")) expect_false(is.null(L[[k]]), label = paste(id, k))
    expect_true(L$quiz$correct %in% L$quiz$options, label = id)
    expect_true(all(L$refs %in% names(REFS)), label = id)
    expect_true(!is.null(L$try$action) || L$try$example %in% names(EXAMPLES), label = id)
  }
})

test_that("every demo returns a plot and plain-language numbers, reproducibly, without touching the user's RNG", {
  for (id in names(LESSONS)) {
    set.seed(99); u <- runif(1); set.seed(99)
    d1 <- learn_demo(id); expect_identical(runif(1), u)
    expect_s3_class(d1$plot, "ggplot"); expect_true(is.character(d1$text) && length(d1$text) >= 1)
    expect_identical(learn_demo(id)$text, d1$text)                         # same seed, same result
    expect_no_error(ggplot2::ggplotGrob(d1$plot))
  }
})

test_that("lesson simulations show what they claim", {
  # pseudoreplication inflates false positives; unit means stay near 5%
  fp <- learn_with_seed(3, {
    s <- vapply(1:300, function(i) { u <- rnorm(8, 0, sqrt(.4)); y <- rep(u, each = 20) + rnorm(160, 0, sqrt(.6)); g <- rep(1:2, each = 80)
      um <- tapply(y, rep(1:8, each = 20), mean); c(t.test(y[g == 1], y[g == 2])$p.value < .05, t.test(um[1:4], um[5:8])$p.value < .05) }, logical(2))
    rowMeans(s) })
  expect_gt(fp[1], 0.3); expect_lt(fp[2], 0.1)
  expect_match(learn_demo("units", list(icc = 0.4, subs = 20, units = 4))$text[1], "one value per unit gave")
  # fast Welch p values match t.test
  set.seed(1); a <- matrix(rnorm(40), 4); b <- matrix(rnorm(40, .5), 4)
  expect_equal(welch_p_matrix(a, b), vapply(1:4, function(i) t.test(b[i, ], a[i, ])$p.value, 0))
  # power text matches power.t.test; multiple-comparison probabilities are exact
  expect_match(learn_demo("power", list(d = 0.8, n = 10))$text[1], sprintf("%.0f%%", 100 * power.t.test(n = 10, delta = .8)$power))
  expect_match(learn_demo("power", list(d = 0.8))$text[2], sprintf("About %d per group", ceiling(power.t.test(power = .8, delta = .8)$n)))
  expect_match(learn_demo("multiple", list(k = 20))$text[1], "64% chance")
  # the four graph data sets really share mean and SD
  g <- learn_demo("graphs", list(view = "dots"))$plot$data
  expect_equal(as.vector(tapply(g$y, g$Set, mean)), rep(50, 4)); expect_equal(as.vector(tapply(g$y, g$Set, sd)), rep(10, 4))
  # SD stays near 10 while SEM = SD / sqrt(n)
  sp <- learn_demo("spread", list(n = 100))$text
  v <- as.numeric(regmatches(sp, gregexpr("[0-9]+\\.[0-9]", sp))[[1]][1:2]); expect_equal(v[2], round(v[1] / 10, 1), tolerance = 0.06)
})

test_that("the Learn page has the six tabs and every lesson", {
  html <- as.character(ui_learn())
  # each tab needs its own link in the tab bar (a panel nested inside another tab would have none)
  expect_true(grepl('<a[^>]*data-value="graphs"', html))
  for (t in c("Lessons", "Which analysis?", "Key ideas", "Rules &amp; conventions", "Books &amp; papers"))
    expect_true(grepl(sprintf('<a[^>]*data-value="%s"', gsub("?", "\\?", t, fixed = TRUE)), html), label = t)
  expect_equal(lengths(regmatches(html, gregexpr("pw-lesson-demo", html))), length(LESSONS))
  expect_true(grepl('id="dt_branch"', html, fixed = TRUE))
})

test_that("lesson server: demos render, quiz feedback and progress update", {
  shiny::testServer(function(input, output, session) learn_server(input, output, session, list(load_example = function(id) NULL)), {
    session$setInputs(learn_units_units = 4, learn_units_subs = 10, learn_units_icc = 0.3)
    expect_match(as.character(output$learn_text_units$html), "one value per unit")
    session$setInputs(learn_q_units = "90")
    expect_match(as.character(output$learn_fb_units$html), "Not quite")
    session$setInputs(learn_q_units = "3")
    expect_match(as.character(output$learn_fb_units$html), "Correct")
    expect_match(as.character(output$learn_progress$html), "1 of 9")
  })
})
