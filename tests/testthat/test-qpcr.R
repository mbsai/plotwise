for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Noise-free plate: Cq = icpt - log10(copies) / log10(E). Lets every number be checked exactly.
ideal_cq <- function(copies, E, icpt = 38) icpt - log10(copies) / log10(E)
ideal_plate <- function(E = c(REF1 = 1.95, REF2 = 1.90, TGT = 1.80), fold = 8, n = 4, reps = 2, input_sd = 0.3, seed = 1) {
  set.seed(seed)
  base <- c(REF1 = 1e5, REF2 = 3e4, TGT = 2e3)
  rows <- list()
  for (grp in c("Control", "Treated")) for (i in seq_len(n)) {
    inp <- 2^stats::rnorm(1, 0, input_sd)                      # RNA input differs per sample
    for (g in names(E)) { cp <- base[[g]] * inp * if (g == "TGT" && grp == "Treated") fold else 1
      for (r in seq_len(reps)) rows[[length(rows) + 1]] <- data.frame(Sample = paste0(grp, i), Group = grp, Gene = g, Type = "Unknown",
                                                                    Cq = ideal_cq(cp, E[[g]]), Quantity = NA_real_, Run = "1") } }
  for (g in names(E)) for (q in 10^(1:6)) for (r in 1:3)
    rows[[length(rows) + 1]] <- data.frame(Sample = "std", Group = "", Gene = g, Type = "Standard", Cq = ideal_cq(q, E[[g]]) + c(-0.02, 0, 0.02)[r], Quantity = q, Run = "1")
  do.call(rbind, rows)
}

test_that("instrument exports are recognised (QuantStudio and CFX style)", {
  qs <- data.frame(`Sample Name` = c("a", "a", "NTC"), `Target Name` = "GAPDH", Task = c("UNKNOWN", "UNKNOWN", "NTC"),
                   CT = c("21.3", "Undetermined", "Undetermined"), Quantity = "", check.names = FALSE)
  s <- qpcr_standardise(qs)
  expect_equal(s$Type, c("Unknown", "Unknown", "NTC"))
  expect_equal(s$Cq, c(21.3, NA, NA))
  cfx <- data.frame(Well = c("A01", "A02", "A03", "A04"), Target = "ACTB", Content = c("Unkn-01", "Std-01", "NTC", "NRT"),
                    Sample = c("s1", "", "", "s1"), Cq = c("18,2", "20.1", "", "35"), `Starting Quantity (SQ)` = c(NA, 1000, NA, NA), check.names = FALSE)
  s2 <- qpcr_standardise(cfx)
  expect_equal(s2$Type, c("Unknown", "Standard", "NTC", "NoRT"))
  expect_equal(s2$Cq[1], 18.2)                  # decimal comma
  expect_equal(s2$Quantity[2], 1000)
  expect_error(qpcr_standardise(data.frame(Sample = 1, Cq = 2)), "Gene")
})

test_that("efficiency from a dilution series: E = 10^(-1/slope), with a CI", {
  d <- qpcr_standardise(ideal_plate())
  cv <- qpcr_curve(d[d$Type == "Standard" & d$Gene == "TGT", ])
  expect_equal(cv$E, 1.80, tolerance = 1e-3)
  expect_equal(cv$pct, 80, tolerance = 0.1)
  expect_true(cv$pct_lo < cv$pct && cv$pct < cv$pct_hi)
  expect_equal(cv$slope, -1 / log10(1.8), tolerance = 1e-3)
  expect_equal(cv$orders, 5)
  # a perfect 100% curve gives slope -3.32
  cv2 <- qpcr_curve(data.frame(Cq = 35 - log2(10^(1:5)), Quantity = 10^(1:5), Type = "Standard"))
  expect_equal(cv2$slope, -log2(10), tolerance = 1e-9); expect_equal(cv2$pct, 100, tolerance = 1e-9)
  # inverse prediction returns the true quantity, and its prediction interval covers it
  ip <- qpcr_interp(cv, ideal_cq(500, 1.8), k = 3)
  expect_equal(ip$quantity, 500, tolerance = 0.01)
  expect_true(ip$pi_lo < 500 && ip$pi_hi > 500)
})

test_that("LOD and LLOQ come from detection rate and CV per level", {
  s <- data.frame(Type = "Standard", Quantity = rep(c(1e4, 1e3, 1e2, 10, 1), each = 4),
                  Cq = c(ideal_cq(1e4, 2) + c(0, .05, -.05, 0), ideal_cq(1e3, 2) + c(0, .05, -.05, 0), ideal_cq(1e2, 2) + c(0, .08, -.08, 0),
                         ideal_cq(10, 2) + c(-0.9, 0.9, -0.6, 0.6), c(37.5, NA, 38.4, NA)))
  cv <- qpcr_curve(s)
  expect_equal(cv$lod, 10)      # 1-copy level detected in only 2 of 4 wells
  expect_equal(cv$lloq, 100)    # 10-copy level is too variable (CV > 35%)
  expect_equal(cv$uloq, 1e4)
  expect_true(all(cv$levels$used == (cv$levels$Quantity >= 100)))
})

test_that("efficiency-corrected normalisation recovers the true fold change exactly", {
  d <- qpcr_standardise(ideal_plate(fold = 8))
  r <- run_qpcr(d, list(refs = c("REF1", "REF2"), control = "Control"))
  expect_equal(r$stats$FC, 8, tolerance = 1e-3)
  expect_equal(r$efficiency$Efficiency[r$efficiency$Gene == "TGT"], 80, tolerance = 0.1)
  # the 2^-ddCq shortcut (100% efficiency assumed) gets it wrong with these efficiencies
  r100 <- run_qpcr(d, list(refs = c("REF1", "REF2"), control = "Control", eff = list(REF1 = 100, REF2 = 100, TGT = 100)))
  expect_gt(abs(log2(r100$stats$FC) - 3), 0.5)
  expect_true(any(grepl("Entered by you", r100$efficiency$Source)))
  # control group scaled to 1
  expect_equal(r$summary$`Relative expression`[r$summary$Group == "Control"], 1, tolerance = 1e-9)
})

test_that("two groups: Welch t test on log2 NRQ, one value per biological replicate", {
  d <- qpcr_standardise(ideal_plate(fold = 4, input_sd = 0.3))
  set.seed(3); d$Cq[d$Type == "Unknown"] <- d$Cq[d$Type == "Unknown"] + stats::rnorm(sum(d$Type == "Unknown"), 0, 0.3)
  r <- run_qpcr(d, list(refs = c("REF1", "REF2"), control = "Control"))
  y <- r$nrq[r$nrq$Gene == "TGT", ]
  tt <- t.test(y$log2NRQ[y$Group == "Treated"], y$log2NRQ[y$Group == "Control"])
  expect_equal(r$stats$p, tt$p.value)
  expect_equal(r$stats$FC_lo, 2^tt$conf.int[1]); expect_equal(r$stats$FC_hi, 2^tt$conf.int[2])
  expect_equal(r$stats$n1, 4); expect_equal(nrow(y), 8)     # technical replicates averaged, not counted
  expect_match(r$stats$Test, "Welch")
})

test_that("geNorm M and pairwise variation follow Vandesompele 2002", {
  set.seed(9)
  L <- cbind(A = stats::rnorm(10), B = stats::rnorm(10), C = stats::rnorm(10))
  M <- genorm_m(L)
  expect_equal(unname(M["A"]), mean(c(sd(L[, "A"] - L[, "B"]), sd(L[, "A"] - L[, "C"]))))
  two <- genorm_m(L[, 1:2]); expect_equal(unname(two[1]), unname(two[2]))
  gr <- genorm_rank(L)
  expect_length(gr$ranking, 3)
  expect_equal(gr$ranking[3], names(which.max(M)))
  expect_equal(unname(gr$V), sd(rowMeans(L[, gr$ranking[1:2]]) - rowMeans(L[, gr$ranking[1:3]])))
})

test_that("inter-run calibration removes gene-specific plate offsets", {
  d <- ideal_plate(fold = 8, input_sd = 0)
  d$Run[d$Sample %in% c("Control4", paste0("Treated", 1:4))] <- "2"   # plates unbalanced across groups
  shift <- c(REF1 = 0.4, REF2 = -0.3, TGT = 0.9)
  sel <- d$Run == "2"; d$Cq[sel] <- d$Cq[sel] + shift[d$Gene[sel]]
  irc <- do.call(rbind, lapply(c("1", "2"), function(run) do.call(rbind, lapply(names(shift), function(g)
    data.frame(Sample = "IRC", Group = "", Gene = g, Type = "IRC", Cq = ideal_cq(5e3, c(REF1 = 1.95, REF2 = 1.90, TGT = 1.80)[[g]]) + if (run == "2") shift[[g]] else 0, Quantity = NA, Run = run)))))
  set.seed(4); d$Cq[d$Type == "Unknown"] <- d$Cq[d$Type == "Unknown"] + stats::rnorm(sum(d$Type == "Unknown"), 0, 1e-4)
  s <- qpcr_standardise(rbind(d, irc))
  r <- run_qpcr(s, list(refs = c("REF1", "REF2"), control = "Control"))
  expect_equal(r$stats$FC, 8, tolerance = 1e-3)
  expect_equal(diff(r$calibration$`Shift (cycles)`[r$calibration$Gene == "TGT"]), 0.9, tolerance = 1e-6)
  noirc <- run_qpcr(qpcr_standardise(d), list(refs = c("REF1", "REF2"), control = "Control"))
  expect_true(any(grepl("inter-run calibrators", noirc$notes$text)))
  expect_gt(abs(noirc$stats$FC - 8), 0.5)
})

test_that("controls, flags and validation messages", {
  d <- ideal_plate()
  d <- rbind(d, data.frame(Sample = "NTC", Group = "", Gene = "TGT", Type = "NTC", Cq = 28, Quantity = NA, Run = "1"))
  r <- run_qpcr(qpcr_standardise(d), list(refs = c("REF1", "REF2")))
  expect_equal(r$controls$Amplified[r$controls$Gene == "TGT"], 1)
  # TGT control samples sit near Cq 25: within 5 cycles of the NTC at 28
  expect_true(any(grepl("negative control", r$reps$Flag[r$reps$Gene == "TGT"])))
  expect_true(any(grepl("NTC", r$notes$text)))
  expect_true(any(grepl("No no-template control", r$notes$text)))   # REF genes have no NTC
  bad <- d; bad$Group <- ""
  expect_error(run_qpcr(qpcr_standardise(bad)), "Group")
  one <- d[d$Gene == "TGT", ]
  expect_error(run_qpcr(qpcr_standardise(one)), "Only one gene")
  r1 <- run_qpcr(qpcr_standardise(ideal_plate()), list(refs = "REF1"))
  expect_true(any(grepl("Only one reference gene", r1$notes$text)))
  expect_null(r1$ref_info)
})

test_that("reference genes that change with treatment are caught", {
  d <- ideal_plate(fold = 4, input_sd = 0.05)
  sel <- d$Gene == "REF2" & d$Group == "Treated"
  d$Cq[sel] <- d$Cq[sel] - 1.5          # REF2 induced ~3-fold by the treatment
  r <- run_qpcr(qpcr_standardise(d), list(refs = c("REF1", "REF2")))
  expect_lt(r$nf_test$p, 0.05)
  expect_true(any(grepl("normalisation factor differs", r$notes$text)))
})

test_that("three groups: Dunnett vs control (default) or Tukey (all pairs)", {
  r <- run_qpcr(qpcr_standardise(qpcr_example()), list(refs = c("ACTB", "GAPDH", "RPL13A"), control = "Control"))
  hs <- r$stats[r$stats$Gene == "HSPA1A", ]
  expect_equal(hs$Comparison, c("Heat 1 h vs Control", "Heat 4 h vs Control"))
  expect_true(hs$FC_lo[1] < 24 && 24 < hs$FC_hi[1])   # simulated truth
  expect_true(hs$FC_lo[2] < 9 && 9 < hs$FC_hi[2])
  expect_match(hs$Test[1], "Dunnett")
  ra <- run_qpcr(qpcr_standardise(qpcr_example()), list(refs = c("ACTB", "GAPDH", "RPL13A"), control = "Control", compare = "all"))
  expect_equal(sum(ra$stats$Gene == "HSPA1A"), 3)
  expect_match(ra$stats$Test[1], "Tukey")
  expect_length(r$curves, 5)
  expect_false(is.null(r$calibration))
  expect_equal(r$ref_info$ranking[1], "ACTB")
})

test_that("MIQE 2.0 checklist, methods text, legend and report", {
  r <- run_qpcr(qpcr_standardise(qpcr_example()), list(refs = c("ACTB", "GAPDH"), control = "Control"))
  ck <- r$checklist
  expect_equal(nrow(ck), 53)
  expect_equal(as.vector(table(ck$Section)), c(8, 13, 7, 6, 19))
  expect_equal(sum(ck$`Filled by` == "Plotwise (check)"), 15)
  expect_true(all(ck$Provided[ck$`Filled by` != ""] %in% c("Yes", "No")))
  m <- qpcr_methods_text(r)
  expect_false(grepl("\\bNA\\b", m)); expect_match(m, "geometric mean of 2 reference genes"); expect_match(m, "MIQE 2.0")
  expect_match(qpcr_legend_text(r), "biological replicate")
  expect_length(qpcr_sentences(r), nrow(r$stats))
  sh <- qpcr_report_sheets(r, ck, qpcr_standardise(qpcr_example()))
  expect_true(all(c("MIQE 2.0 checklist", "Fold changes", "NRQ per sample", "Cq per well", "Standard curve levels") %in% names(sh)))
  f <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(sh, f); expect_gt(file.size(f), 5000)
})

test_that("qPCR graphs build", {
  r <- run_qpcr(qpcr_standardise(qpcr_example()), list(refs = c("ACTB", "GAPDH", "RPL13A"), control = "Control"))
  for (p in list(qpcr_plot_expression(r), qpcr_plot_expression(r, genes = "DNAJB1"), qpcr_plot_foldchange(r), qpcr_plot_curves(r), qpcr_plot_refs(r)))
    expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  expect_equal(log2_breaks(c(0.6, 40)), 2^(-1:6))
  expect_true(1 %in% log2_breaks(c(0.3, 300)))
})

test_that("analysis plan follows the available data", {
  full <- qpcr_assess(qpcr_standardise(qpcr_example()), c("ACTB", "GAPDH", "RPL13A"))
  expect_equal(full$steps$Step, c("PCR efficiency", "Reference genes", "Biological replicates", "Technical replicates", "Negative controls", "Plates"))
  expect_equal(full$steps$Status[2:3], c("ideal", "ideal"))
  d <- qpcr_standardise(qpcr_example()); d <- d[d$Type == "Unknown" & d$Sample %in% c("Ctrl-1", "Ctrl-2", "H1-1", "H1-2"), ]
  a <- qpcr_assess(d, "GAPDH")
  expect_equal(a$steps$Status, c("limited", "limited", "limited", "ok", "limited", "ok"))   # all on one plate
  expect_match(a$steps$Plan[1], "2\\^")
  ae <- qpcr_assess(d, "GAPDH", eff_manual = list(GAPDH = 95, HSPA1A = 92, ACTB = 98, RPL13A = 90, DNAJB1 = 97))
  expect_equal(ae$steps$Status[1], "ok")
  one <- qpcr_assess(d[d$Sample %in% c("Ctrl-1", "H1-1"), ], c("ACTB", "GAPDH"))
  expect_equal(one$steps$Status[3], "missing"); expect_false(one$stats_possible)
})

test_that("fallbacks: 100% efficiency equals 2^-ddCq, n = 1 is descriptive, single reference gene", {
  d <- qpcr_standardise(qpcr_example()); d <- d[d$Type == "Unknown" & d$Run == "Plate 1", ]
  r <- run_qpcr(d, list(refs = c("ACTB", "GAPDH")))
  expect_equal(r$mode$eff, "assumed"); expect_match(r$mode$label, "100% efficiency")
  # relative expression = 2^-(dCq - mean dCq of controls)
  x <- r$nrq[r$nrq$Gene == "HSPA1A", ]
  expect_equal(x$NRQ, 2^-(x$dCq - mean(x$dCq[x$Group == "Control"])), tolerance = 1e-10)
  ref_ddcq <- with(x, 2^-(mean(dCq[Group == "Heat 1 h"]) - mean(dCq[Group == "Control"])))
  expect_equal(r$stats$FC[r$stats$Gene == "HSPA1A"], ref_ddcq, tolerance = 1e-10)
  expect_match(qpcr_methods_text(r), "2\\^\u2212\u0394\u0394Cq")
  expect_equal(sum(grepl("100% efficiency was assumed", r$notes$text)), 1)
  d1 <- d[d$Sample %in% c("Ctrl-1", "H1-1"), ]
  r1 <- run_qpcr(d1, list(refs = "GAPDH"))
  expect_true(all(is.na(r1$stats$p))); expect_true(all(grepl("^Descriptive", r1$stats$Test)))
  expect_match(qpcr_methods_text(r1), "no statistical test")
  expect_match(qpcr_legend_text(r1), "No error bars")
  expect_equal(r1$mode$norm, "single")
  r3 <- run_qpcr(qpcr_standardise(qpcr_example())[qpcr_standardise(qpcr_example())$Sample %in% c("Ctrl-1", "H1-1", "H4-1") , ], list(refs = "GAPDH"))
  expect_true(all(grepl("^Descriptive", r3$stats$Test[r3$stats$Gene == "HSPA1A"])))
})

test_that("bar graphs, fold-change bars and absolute quantities build", {
  r <- run_qpcr(qpcr_standardise(qpcr_example()), list(refs = c("ACTB", "GAPDH", "RPL13A")))
  for (p in list(qpcr_plot_expression(r, style = "bars", error = "sd"), qpcr_plot_expression(r, style = "bars", axis = "linear", show_points = FALSE),
                 qpcr_plot_expression(r, error = "none"), qpcr_plot_foldchange(r, style = "bars"), qpcr_plot_absolute(r)))
    expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  s <- r$summary[1, ]
  expect_equal(s$SD_hi, 2^(s$`Mean log2 NRQ` + s$`SD log2 NRQ`))
  expect_match(qpcr_legend_text(r, style = "bars", error = "sd"), "geometric SD")
})
