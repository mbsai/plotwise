for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))
# Animal models module (R/animal.R): each analysis is checked against base R / established
# packages computed independently in the test.

animal_methods <- function() names(ADV_METHODS)[vapply(ADV_METHODS, function(x) x$family %in% ANIMAL_FAMILIES && is.null(x$workspace), TRUE)]
run_ex <- function(m, roles = list(), opts = list()) { x <- ADV_METHODS[[m]]$example(); run_adv(m, x$data, utils::modifyList(x$roles, roles), utils::modifyList(x$opts %||% list(), opts)) }

test_that("every animal method runs on its example and stays off the Advanced page", {
  for (m in animal_methods()) {
    e <- ADV_METHODS[[m]]$example
    r <- if (is.null(e)) run_adv(m, NULL) else suppressWarnings(run_ex(m))
    expect_true(length(r$summary) >= 1 && nzchar(r$methods), info = m)
    expect_true(all(r$refs %in% names(REFS)), info = m)
    for (p in r$plots) expect_s3_class(p, "ggplot")
  }
  adv_ids <- unlist(adv_choices(ADV_PAGE_FAMILIES()), use.names = FALSE)
  expect_false(any(animal_methods() %in% adv_ids))
  expect_setequal(unlist(adv_choices(ANIMAL_FAMILIES), use.names = FALSE), animal_methods())
  # every organism card opens a workspace with analyses, or its own page (Drosophila)
  for (k in names(ANIMAL_ORGS)) { o <- ANIMAL_ORGS[[k]]
    if (is.null(o$page)) expect_true(length(unlist(adv_choices(o$families))) >= 1, info = k) else expect_equal(o$page, "drosophila") }
  expect_setequal(unlist(lapply(ANIMAL_ORGS, `[[`, "families")), ANIMAL_FAMILIES)
})

test_that("group comparison matches t.test, oneway.test and kruskal.test", {
  set.seed(1); v <- c(rnorm(6, 10), rnorm(6, 12, 2), rnorm(6, 11)); g <- factor(rep(c("C", "A", "B"), each = 6), levels = c("C", "A", "B"))
  r <- an_compare(v, g)
  expect_equal(r$overall$p, oneway.test(v ~ g)$p.value)
  expect_equal(r$overall$`p (rank-based)`, kruskal.test(v ~ g)$p.value)
  t1 <- t.test(v[g == "A"], v[g == "C"])
  expect_equal(r$pairwise$p[1], t1$p.value); expect_equal(r$pairwise$`95% CI low`[1], t1$conf.int[1])
  expect_equal(r$pairwise$`p (Holm)`, p.adjust(r$pairwise$p, "holm"))
  r2 <- an_compare(v[g != "B"], droplevels(g[g != "B"]))
  expect_equal(r2$p, t.test(v[g == "A"], v[g == "C"])$p.value)
  expect_error(an_compare(c(1, 1, 1, 2, 3, 4), factor(rep(c("a", "b"), each = 3))), "no spread")
})

test_that("unit handling averages within cages and refuses cages spanning groups; IDs must be unique to one group", {
  u <- an_unit_values(c(1, 3, 5, 7, 2, 4), c("a", "a", "a", "a", "b", "b"), NULL, c("c1", "c1", "c2", "c2", "c3", "c3"))
  expect_equal(sort(u$data$Value), c(2, 3, 6)); expect_true(u$unit)
  expect_error(an_unit_values(1:4, c("a", "b", "a", "b"), NULL, c("c1", "c1", "c2", "c2")), "must belong to one group")
  d <- data.frame(Mouse = c("m1", "m1", "m2", "m2"), Group = c("A", "B", "A", "A"), Latency = c(10, 20, 30, 40))
  expect_error(run_adv("an_rotarod", d, list(id = "Mouse", group = "Group", latency = "Latency")), "more than one group")
})

test_that("trapezoid AUC equals the integral of the linear interpolation", {
  x <- c(0, 15, 30, 60, 90, 120); y <- c(7, 15, 18, 14, 10, 8)
  expect_equal(an_auc(x, y), integrate(approxfun(x, y), 0, 120, subdivisions = 1000)$value, tolerance = 1e-6)
  expect_equal(an_auc(rev(x), rev(y)), an_auc(x, y))
})

test_that("body weight: % change, mixed-model F test equals lme4 / lmerTest, AUC option", {
  skip_if_not_installed("lmerTest")
  x <- ADV_METHODS$an_bodyweight$example()
  r <- run_ex("an_bodyweight")
  d <- x$data; names(d) <- c("ID", "Group", "Day", "W")
  base <- ave(d$W, d$ID, FUN = function(v) v[1]); d$pct <- 100 * (d$W / base - 1)
  dm <- d[d$Day > 0, ]; dm$DayF <- factor(dm$Day); dm$Group <- relevel(factor(dm$Group), "Vehicle")
  lm4 <- lmerTest::lmer(pct ~ Group * DayF + (1 | ID), data = dm)
  a4 <- anova(lm4, ddf = "Kenward-Roger")
  ft <- r$tables$`Mixed model (F tests)`
  expect_equal(ft$F[ft$Term == "Group × time"], a4["Group:DayF", "F value"], tolerance = 1e-4)
  expect_equal(ft$p[ft$Term == "Group × time"], a4["Group:DayF", "Pr(>F)"], tolerance = 1e-3)
  sm <- r$tables$`Summary by time`
  expect_equal(sm$`Mean change (%)`[sm$Group == "Vehicle" & sm$Time == 14], mean(d$pct[d$Group == "Vehicle" & d$Day == 14]))
  ra <- run_ex("an_bodyweight", opts = list(analysis = "auc"))
  avg <- sapply(split(d, d$ID), function(z) an_auc(z$Day, z$pct) / 14)
  grp <- sapply(split(d$Group, d$ID), `[`, 1)
  expect_equal(ra$tables$`Group comparison`$p, oneway.test(avg ~ factor(grp))$p.value)
  ep <- r$tables$`Humane end points`
  expect_equal(sum(ep$`Reached endpoint` == "yes"), sum(tapply(d$pct, d$ID, min) <= -20))
})

test_that("tumour growth: L x W^2 / 2, TGI, growth rates vs lme4, log-rank vs survdiff", {
  x <- ADV_METHODS$an_tumour$example(); r <- run_ex("an_tumour")
  d <- x$data; d$V <- pmax(d$`Length (mm)`, d$`Width (mm)`) * pmin(d$`Length (mm)`, d$`Width (mm)`)^2 / 2
  tgi <- r$tables$`Growth inhibition (TGI)`; day <- tgi$Day[1]
  m <- function(g, t) mean(d$V[d$Group == g & d$Day == t])
  expect_equal(tgi$`TGI (%)`[tgi$Group == "Drug A"], 100 * (1 - (m("Drug A", day) - m("Drug A", 0)) / (m("Vehicle", day) - m("Vehicle", 0))))
  d$lv <- log(d$V); d$Group <- relevel(factor(d$Group), "Vehicle")
  f4 <- lme4::lmer(lv ~ Day * Group + (Day | Mouse), data = d, REML = TRUE)
  gr <- r$tables$`Growth rate`
  expect_equal(gr$`Growth rate (per day, log scale)`[gr$Group == "Vehicle"], unname(lme4::fixef(f4)["Day"]), tolerance = 1e-3)
  expect_equal(gr$`Growth rate (per day, log scale)`[gr$Group == "Drug A"], unname(lme4::fixef(f4)["Day"] + lme4::fixef(f4)["Day:GroupDrug A"]), tolerance = 1e-3)
  tte <- do.call(rbind, lapply(split(d, d$Mouse), function(a) { a <- a[order(a$Day), ]; h <- which(a$V >= 1500)
    data.frame(g = a$Group[1], t = if (length(h)) a$Day[h[1]] else max(a$Day), e = as.integer(length(h) > 0)) }))
  sd <- survival::survdiff(survival::Surv(t, e) ~ g, data = tte)
  expect_match(r$summary[3], gsub("= < ", "< ", sprintf("log-rank p = %s", adv_p(pchisq(sd$chisq, 2, lower.tail = FALSE))), fixed = TRUE), fixed = TRUE)
  rv <- run_adv("an_tumour", transform(d[, c("Mouse", "Group", "Day")], Volume = d$V), list(id = "Mouse", group = "Group", day = "Day", volume = "Volume"), list(control = "Vehicle"))
  expect_equal(rv$tables$`Growth inhibition (TGI)`$`TGI (%)`, tgi$`TGI (%)`)
})

test_that("GTT: total and incremental AUC per animal, cage as unit, ITT baseline uses raw glucose", {
  x <- ADV_METHODS$an_gtt$example(); d <- x$data
  r <- run_ex("an_gtt"); per <- r$tables$`Per animal`
  z <- d[d$Mouse == per$ID[1], ]
  expect_equal(per$Total[1], an_auc(z$`Time (min)`, z$`Glucose (mmol/L)`))
  expect_equal(per$Incremental[1], per$Total[1] - z$`Glucose (mmol/L)`[z$`Time (min)` == 0] * 120)
  rc <- run_ex("an_gtt", roles = list(unit = "Cage"))
  expect_equal(sum(rc$tables$Summary$n), length(unique(d$Cage)))
  ri <- run_ex("an_gtt", opts = list(test = "itt"))
  expect_equal(ri$tables$`Per animal`$Baseline, per$Baseline)
})

test_that("Morris water maze probe trial vs chance equals one-sample t tests", {
  skip_if_not_installed("lmerTest")
  x <- ADV_METHODS$an_mwm$example(); r <- run_ex("an_mwm"); d <- x$data
  pr <- aggregate(`Probe % target` ~ Mouse + Group, d, mean)
  one <- r$tables$`Probe vs chance`
  expect_equal(one$`p (vs 25% chance)`[one$Group == "Transgenic"], t.test(pr$`Probe % target`[pr$Group == "Transgenic"], mu = 25)$p.value)
  dl <- aggregate(`Escape latency (s)` ~ Mouse + Group + Day, d, mean); names(dl)[4] <- "lat"; dl$DayF <- factor(dl$Day)
  a4 <- anova(lmerTest::lmer(lat ~ Group * DayF + (1 | Mouse), data = dl), ddf = "Kenward-Roger")
  at <- r$tables$`Acquisition (mixed model)`
  expect_equal(at$F[at$Term == "Group × day"], a4["Group:DayF", "F value"], tolerance = 1e-4)
})

test_that("elevated plus maze percentages and open field", {
  x <- ADV_METHODS$an_maze$example(); r <- run_ex("an_maze"); d <- x$data
  pct <- 100 * d$`Open time (s)` / (d$`Open time (s)` + d$`Closed time (s)`)
  expect_equal(r$tables$`Group comparisons`$p[1], oneway.test(pct ~ factor(d$Group))$p.value)
  of <- data.frame(Mouse = d$Mouse, Group = d$Group, Dist = d$`Open time (s)` * 10, Cen = d$`Open entries` * 3, Dur = 600)
  ro <- run_adv("an_maze", of, list(id = "Mouse", group = "Group", distance = "Dist", centre_time = "Cen", duration = "Dur"), list(assay = "openfield"))
  expect_equal(ro$tables$`Group comparisons`$Outcome, c("Distance travelled", "% time in centre"))
  expect_error(run_adv("an_maze", of, list(id = "Mouse", group = "Group"), list(assay = "epm")), "open-arm")
})

test_that("zebrafish LC50 equals the logistic model on log10 concentration (MASS::dose.p)", {
  x <- ADV_METHODS$zf_fet$example(); r <- run_ex("zf_fet"); d <- x$data
  names(d) <- c("conc", "plate", "n", "y"); tr <- aggregate(cbind(n, y) ~ conc, d[d$conc > 0, ], sum)
  tr <- d[d$conc > 0, ]
  fit <- glm(cbind(y, n - y) ~ log10(conc), family = binomial, data = tr)
  disp <- sum(residuals(fit, "pearson")^2) / fit$df.residual
  if (disp > 1.5) fit <- glm(cbind(y, n - y) ~ log10(conc), family = quasibinomial, data = tr)
  b <- coef(fit)
  expect_equal(r$tables$`Concentration-response`$Concentration, unname(10^(-b[1] / b[2])), tolerance = 1e-8)
  expect_true(r$tables$`Concentration-response`$`95% CI low` < 10^(-b[1] / b[2]))
  rp <- run_ex("zf_fet", opts = list(link = "probit", x = 10))
  expect_match(rp$tables$`Concentration-response`$Estimate, "LC10")
  expect_true(any(grepl("90%", r$notes)))
})

test_that("zebrafish rates: replicate is the unit; quasi-binomial F test equals anova.glm", {
  x <- ADV_METHODS$zf_rates$example(); r <- run_ex("zf_rates"); d <- x$data
  pct <- 100 * d$Malformed / d$Embryos; g <- relevel(factor(d$Group), "Control")
  expect_equal(r$tables$`Group comparison`$p[1], oneway.test(pct ~ g)$p.value)
  qb <- anova(glm(cbind(Malformed, Embryos - Malformed) ~ g, family = quasibinomial, data = d), test = "F")
  expect_equal(r$tables$`Group comparison`$p[2], qb$`Pr(>F)`[2])
})

test_that("larval locomotion summarises light and dark per larva; morphometrics average per larva and clutch", {
  x <- ADV_METHODS$zf_locomotion$example(); r <- run_ex("zf_locomotion"); d <- x$data
  l1 <- d[d$Larva == d$Larva[1], ]
  pl <- r$tables$`Per larva`; row <- pl[pl$ID == d$Larva[1], ]
  expect_equal(row$Dark, mean(l1$`Distance (mm)`[l1$Phase == "dark"])); expect_equal(row$Light, mean(l1$`Distance (mm)`[l1$Phase == "light"]))
  xm <- ADV_METHODS$zf_morph$example(); rm <- run_ex("zf_morph"); dm <- xm$data
  lar <- aggregate(`Heart rate (bpm)` ~ Larva + Clutch + Group, dm, mean); cl <- aggregate(`Heart rate (bpm)` ~ Clutch + Group, lar, mean)
  expect_equal(rm$tables$`Group comparison`$p, oneway.test(cl$`Heart rate (bpm)` ~ factor(cl$Group))$p.value)
  expect_equal(sum(rm$tables$Summary$n), nrow(cl))
})

test_that("ARRIVE Essential 10 lists missing items", {
  r <- run_adv("an_arrive", NULL, list(), list(design = "Two groups, vehicle and drug; the mouse is the unit.", n = "10 per group (guided planner)."))
  expect_equal(sum(r$tables$`Essential 10 checklist`$Status == "Given"), 2)
  expect_match(r$summary[2], "Randomisation")
  expect_match(r$methods, "vehicle and drug")
})

test_that("Animal models page is a separate module with its own ids", {
  h <- as.character(app_ui())
  expect_match(h, 'data-value="animal"', fixed = TRUE)
  expect_match(h, "anm_method", fixed = TRUE); expect_match(h, "start_animal", fixed = TRUE)
  expect_match(h, "Model organisms", fixed = TRUE); expect_match(h, "Back to Model organisms", fixed = TRUE)
  expect_match(h, "pw-fly-icon", fixed = TRUE)
  for (k in names(ANIMAL_ORGS)) expect_match(h, sprintf("data-org=\"%s\"", k), fixed = TRUE)
  expect_match(as.character(ui_drosophila()), "pw-org-switch", fixed = TRUE)
  expect_match(h, "Which organism are you working with?", fixed = TRUE); expect_match(h, "anm_method_list", fixed = TRUE)
  expect_false(grepl('id="start_drosophila"', h, fixed = TRUE))
  expect_true("mod:animal" %in% names(QUICK_JUMP_MODULES))
  expect_true(all(ANIMAL_REFS_ALL %in% names(REFS)))
})

test_that("Model organisms server: a card opens that organism's workspace and lists only its analyses", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(anm_org = "zebrafish"); session$flushReact()
    expect_equal(output$anm_ws_title, "Zebrafish experimental assays")
    html <- as.character(output$anm_method_list$html)
    expect_match(html, "Embryo toxicity", fixed = TRUE); expect_false(grepl("Rotarod", html, fixed = TRUE))
    session$setInputs(anm_org = "mouse"); session$flushReact()
    html <- as.character(output$anm_method_list$html)
    expect_match(html, "Rotarod", fixed = TRUE); expect_false(grepl("Embryo toxicity", html, fixed = TRUE))
    session$setInputs(anm_method = "an_rotarod"); session$flushReact()
    expect_match(as.character(output$anm_method_list$html), "pw-mod-nav-item active\"[^>]*>\\s*<i[^>]*></i>\\s*<span>Rotarod", perl = TRUE)
  }))
})

test_that("each organism assay hands its analysed values to the Graph editor as a valid table", {
  for (m in c("an_bodyweight", "an_tumour", "an_gtt", "an_rotarod", "an_mwm", "an_maze", "zf_fet", "zf_rates", "zf_locomotion", "zf_morph")) {
    x <- ADV_METHODS[[m]]$example(); r <- suppressWarnings(run_adv(m, x$data, x$roles, x$opts))
    h <- r$handoff
    expect_false(is.null(h), info = m)
    expect_length(validate_table(h$tbl), 0)
    p <- suppressWarnings(build_plot(h$tbl, utils::modifyList(default_spec(h$tbl$type), h$spec)))
    expect_true(inherits(p, "ggplot"), info = m)
  }
  # one value per animal: the editor copy holds exactly the values that were compared
  x <- ADV_METHODS$an_rotarod$example(); r <- run_adv("an_rotarod", x$data, x$roles, x$opts)
  expect_equal(sum(!is.na(unlist(r$handoff$tbl$data))), sum(r$tables$Summary$n))
})
