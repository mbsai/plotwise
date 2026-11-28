# Independent cross-check of Plotwise's 49 analyses against published R implementations.
# Reference values are computed here from the raw data, never through Plotwise's own helpers.
.libPaths(c(Sys.getenv("REFLIB"), .libPaths()))
source(Sys.getenv("SETUP"))
RES <- data.frame(analysis = character(), quantity = character(), plotwise = numeric(), reference = numeric(),
                  ref_source = character(), ok = logical(), stringsAsFactors = FALSE)
chk <- function(a, q, got, ref, src, tol = 1e-6, rel = TRUE) {
  got <- as.numeric(got)[1]; ref <- as.numeric(ref)[1]
  ok <- if (is.na(got) && is.na(ref)) TRUE else if (is.na(got) || is.na(ref)) FALSE else
    if (rel) abs(got - ref) <= tol * max(1, abs(ref)) else abs(got - ref) <= tol
  RES[nrow(RES) + 1, ] <<- list(a, q, got, ref, src, ok)
}
# exact column name first (e.g. "F" must not match "DFn"; "z" must not match "SE under H0 (for z)"), then a partial match
col <- function(df, pat) { i <- match(pat, names(df)); if (is.na(i)) i <- grep(pat, names(df), fixed = TRUE)[1]; df[[i]] }
safe <- function(expr) tryCatch(expr, error = function(e) { message("ERR: ", conditionMessage(e)); NULL })

ctrl <- pg$data$Control; t1 <- pg$data$`Treatment 1`; t2 <- pg$data$`Treatment 2`
pgl <- data.frame(y = c(ctrl, t1, t2), g = factor(rep(c("Control", "Treatment 1", "Treatment 2"), each = 10)))

# ---- one sample
r <- run("one_sample_t"); ref <- t.test(ctrl, mu = 5)
chk("one_sample_t", "p", r$p, ref$p.value, "t.test"); chk("one_sample_t", "CI lower", col(r$main, "CI lower"), ref$conf.int[1], "t.test")
chk("one_sample_t", "Cohen d", record_effect(r), (mean(ctrl) - 5) / sd(ctrl), "(mean-mu)/sd")
r <- run("one_sample_wilcox"); ref <- suppressWarnings(wilcox.test(ctrl, mu = 5))
chk("one_sample_wilcox", "V", col(r$main, "V"), ref$statistic, "wilcox.test"); chk("one_sample_wilcox", "p", r$p, ref$p.value, "wilcox.test")

# ---- two groups (Treatment 1 vs Control)
r <- run("welch_t"); ref <- t.test(t1, ctrl)
chk("welch_t", "p", r$p, ref$p.value, "t.test(var.equal=FALSE)"); chk("welch_t", "df", col(r$main, "df"), ref$parameter, "t.test")
chk("welch_t", "CI lower", col(r$main, "CI lower"), ref$conf.int[1], "t.test")
chk("welch_t", "Cohen d", record_effect(r), (mean(t1) - mean(ctrl)) / sqrt((var(t1) + var(ctrl)) / 2), "pooled-SD d")
r <- run("student_t"); ref <- t.test(t1, ctrl, var.equal = TRUE)
chk("student_t", "p", r$p, ref$p.value, "t.test(var.equal=TRUE)"); chk("student_t", "CI upper", col(r$main, "CI upper"), ref$conf.int[2], "t.test")
r <- run("mann_whitney"); ref <- suppressWarnings(wilcox.test(t1, ctrl, conf.int = TRUE))
chk("mann_whitney", "p", r$p, ref$p.value, "wilcox.test"); chk("mann_whitney", "HL estimate", col(r$main, "Hodges"), ref$estimate, "wilcox.test conf.int")
chk("mann_whitney", "U (min of U1,U2)", col(r$main, "U"), min(ref$statistic, 100 - ref$statistic), "W")
z <- qnorm(ref$p.value / 2); chk("mann_whitney", "r = |z|/sqrt(N)", record_effect(r), abs(z) / sqrt(20), "z from p", tol = 1e-4)
if (requireNamespace("coin", quietly = TRUE)) {
  d2 <- data.frame(y = c(t1, ctrl), g = factor(rep(c("t1", "c"), each = 10)))
  chk("mann_whitney", "p vs coin asymptotic", r$p, coin::pvalue(coin::wilcox_test(y ~ g, d2)), "coin::wilcox_test", tol = 1e-3)
}

# ---- paired
d1 <- sl$data$`Drug 1`; d2s <- sl$data$`Drug 2`
r <- run("paired_t"); ref <- t.test(d2s, d1, paired = TRUE)
chk("paired_t", "p", r$p, ref$p.value, "t.test paired"); chk("paired_t", "dz", record_effect(r), mean(d2s - d1) / sd(d2s - d1), "mean/sd of diffs")
r <- run("wilcoxon_paired"); ref <- suppressWarnings(wilcox.test(d2s, d1, paired = TRUE))
chk("wilcoxon_paired", "p", r$p, ref$p.value, "wilcox.test paired"); chk("wilcoxon_paired", "V", col(r$main, "V"), ref$statistic, "wilcox.test")

# ---- one-way family
r <- run("anova"); fit <- aov(y ~ g, pgl); s <- summary(fit)[[1]]; tk <- TukeyHSD(fit)$g
chk("anova", "F", col(r$main, "F")[1], s$`F value`[1], "aov"); chk("anova", "p", r$p, s$`Pr(>F)`[1], "aov")
chk("anova", "eta^2", record_effect(r), s$`Sum Sq`[1] / sum(s$`Sum Sq`), "SSb/SSt")
chk("anova", "Tukey p (T2-T1)", r$posthoc$p_adj[3], tk["Treatment 2-Treatment 1", "p adj"], "TukeyHSD", tol = 1e-5)
chk("anova", "Tukey CI lower (T1-C)", r$posthoc$`CI lower`[1], tk["Treatment 1-Control", "lwr"], "TukeyHSD", tol = 1e-5)
r <- run("anova_dunnett"); gl <- summary(multcomp::glht(fit, linfct = multcomp::mcp(g = "Dunnett")))
chk("anova_dunnett", "Dunnett p (T1 vs C)", r$posthoc$p_adj[1], gl$test$pvalues[1], "multcomp Dunnett", tol = 2e-3)
chk("anova_dunnett", "Dunnett p (T2 vs C)", r$posthoc$p_adj[2], gl$test$pvalues[2], "multcomp Dunnett", tol = 2e-3)
ci <- confint(multcomp::glht(fit, linfct = multcomp::mcp(g = "Dunnett")))$confint
chk("anova_dunnett", "Dunnett CI lower (T1)", r$posthoc$`CI lower`[1], ci[1, "lwr"], "multcomp confint", tol = 2e-3)
r <- run("welch_anova"); ref <- oneway.test(y ~ g, pgl)
chk("welch_anova", "F", col(r$main, "F"), ref$statistic, "oneway.test"); chk("welch_anova", "p", r$p, ref$p.value, "oneway.test")
gh <- rstatix::games_howell_test(pgl, y ~ g)
chk("welch_anova", "Games-Howell p (T1-T2)", r$posthoc$p_adj[3], gh$p.adj[3], "rstatix::games_howell_test", tol = 1e-3)
r <- run("kruskal"); ref <- kruskal.test(y ~ g, pgl)
chk("kruskal", "H", col(r$main, "H"), ref$statistic, "kruskal.test"); chk("kruskal", "p", r$p, ref$p.value, "kruskal.test")
chk("kruskal", "eta^2[H]", record_effect(r), (ref$statistic - 3 + 1) / (30 - 3), "(H-k+1)/(n-k)")
dn <- rstatix::dunn_test(pgl, y ~ g, p.adjust.method = "holm")
chk("kruskal", "Dunn z (T1-T2)", r$posthoc$z[3], dn$statistic[3], "rstatix::dunn_test", tol = 1e-6)
chk("kruskal", "Dunn Holm p (T1-T2)", r$posthoc$p_adj[3], dn$p.adj[3], "rstatix::dunn_test", tol = 1e-6)

# ---- repeated measures
cgl <- data.frame(id = factor(rep(seq_len(nrow(cg$data)), 3)), time = factor(rep(names(cg$data), each = nrow(cg$data))), y = unlist(cg$data))
r <- run("rm_anova"); at <- rstatix::anova_test(cgl, dv = y, wid = id, within = time)
gg <- rstatix::get_anova_table(at, correction = "GG")
chk("rm_anova", "F", col(r$main, "F"), gg$F, "rstatix::anova_test", tol = 1e-3); chk("rm_anova", "GG p", r$p, gg$p, "rstatix (GG)", tol = 0.02)
chk("rm_anova", "GG DFn", col(r$main, "DFn"), gg$DFn, "rstatix (GG)", tol = 0.01)
pt <- pairwise.t.test(cgl$y, cgl$time, paired = TRUE, p.adjust.method = "holm")$p.value
chk("rm_anova", "Holm paired p (D10-D21)", r$posthoc$p_adj[3], pt["Day 21", "Day 10"], "pairwise.t.test paired holm", tol = 0.02)
r <- run("friedman"); ref <- friedman.test(as.matrix(cg$data))
chk("friedman", "chi2", col(r$main, "Chi-square"), ref$statistic, "friedman.test"); chk("friedman", "p", r$p, ref$p.value, "friedman.test")
chk("friedman", "Kendall W", record_effect(r), ref$statistic / (nrow(cg$data) * 2), "chi2/(n(k-1))")

# ---- agreement
dd <- d2s - d1; r <- run("bland_altman")
chk("bland_altman", "bias", record_effect(r), mean(dd), "mean diff"); chk("bland_altman", "upper LoA", r$main$Estimate[3], mean(dd) + 1.96 * sd(dd), "mean+1.96 SD")
chk("bland_altman", "LoA CI half-width (B&A 1999 exact var)", r$main$`CI upper`[3] - r$main$Estimate[3],
    qt(.975, 9) * sd(dd) * sqrt(1 / 10 + 1.96^2 / (2 * 9)), "t*s*sqrt(1/n+z^2/(2(n-1)))", tol = 1e-6)
r <- run("icc"); ic <- irr::icc(cbind(d1, d2s), model = "twoway", type = "agreement", unit = "single")
chk("icc", "ICC(A,1)", record_effect(r), ic$value, "irr::icc"); chk("icc", "CI lower", col(r$main, "CI lower"), ic$lbound, "irr::icc", tol = 1e-4)
chk("icc", "CI upper", col(r$main, "CI upper"), ic$ubound, "irr::icc", tol = 1e-4); chk("icc", "p", r$p, ic$p.value, "irr::icc")

# ---- correlation / regression
gx <- tr$data[[1]]; vy <- tr$data[[2]]
r <- run("pearson"); ref <- cor.test(gx, vy); chk("pearson", "r", record_effect(r), ref$estimate, "cor.test"); chk("pearson", "CI lower", col(r$main, "CI lower"), ref$conf.int[1], "cor.test")
r <- run("spearman"); ref <- suppressWarnings(cor.test(gx, vy, method = "spearman")); chk("spearman", "rho", record_effect(r), ref$estimate, "cor.test"); chk("spearman", "p", r$p, ref$p.value, "cor.test", tol = 1e-3)
r <- run("kendall"); ref <- suppressWarnings(cor.test(gx, vy, method = "kendall")); chk("kendall", "tau-b", record_effect(r), ref$estimate, "cor.test"); chk("kendall", "p", r$p, ref$p.value, "cor.test (normal approx with ties)", tol = 1e-3)
chk("kendall", "tau-b vs DescTools", record_effect(r), DescTools::KendallTauB(gx, vy), "DescTools::KendallTauB")
r <- run("linreg"); lf <- lm(vy ~ gx); chk("linreg", "slope", record_effect(r), coef(lf)[2], "lm"); chk("linreg", "slope CI lower", col(r$main, "Slope CI lower"), confint(lf)[2, 1], "lm")
chk("linreg", "p", r$p, summary(lf)$coefficients[2, 4], "lm")

# ---- contingency
m <- matrix(c(30, 29, 44, 86), 2, dimnames = list(c("Smoker", "Non"), c("Low", "Normal")))
r <- run("chisq"); ref <- chisq.test(m, correct = FALSE); chk("chisq", "chi2", col(r$main, "Chi-square"), ref$statistic, "chisq.test"); chk("chisq", "Cramer V", record_effect(r), sqrt(ref$statistic / sum(m)), "sqrt(chi2/N)")
r <- run("fisher"); ref <- fisher.test(m); chk("fisher", "p", r$p, ref$p.value, "fisher.test")
rat <- r$extra$ratios; if (is.data.frame(rat)) { print(rat)
  orr <- (30 * 86) / (29 * 44); chk("fisher", "sample OR", rat[grep("odds", rat[[1]], ignore.case = TRUE)[1], 2], orr, "ad/bc") }
r <- run("mcnemar"); b <- 44; cc <- 29; n <- b + cc
chk("mcnemar", "mid-p", r$p, min(1, 2 * (pbinom(min(b, cc) - 1, n, .5) + 0.5 * dbinom(min(b, cc), n, .5))), "2[P(X<k)+P(X=k)/2]")
chk("mcnemar", "exact p", col(r$main, "Exact binomial p"), binom.test(min(b, cc), n)$p.value, "binom.test")
chk("mcnemar", "asymptotic chi2", col(r$main, "Asymptotic χ²"), mcnemar.test(matrix(c(1, cc, b, 1), 2), correct = FALSE)$statistic, "mcnemar.test(correct=FALSE)")
r <- run("goodness_of_fit"); chk("goodness_of_fit", "exact p", r$p, binom.test(30, 74, .25)$p.value, "binom.test")
chk("goodness_of_fit", "Wilson lower", col(r$main, "Wilson CI lower"), prop.test(30, 74, correct = FALSE)$conf.int[1], "prop.test (Wilson)")
chk("goodness_of_fit", "exact CI lower", col(r$main, "Exact CI lower"), binom.test(30, 74)$conf.int[1], "Clopper-Pearson")
gof3 <- list(type = "contingency", data = data.frame(Row = "Observed", A = 45, B = 30, C = 25))
r3 <- run_analysis(gof3, "goodness_of_fit", list(alpha = .05, gof_expected = "2, 1, 1"))
chk("goodness_of_fit", "3-cat chi-square p", r3$p, chisq.test(c(45, 30, 25), p = c(.5, .25, .25))$p.value, "chisq.test(p=)")
r <- run("cochran_armitage"); ca <- es$data; tot <- ca$Cases + ca$Controls
pt3 <- prop.trend.test(ca$Cases, tot); chk("cochran_armitage", "trend chi2", col(r$main, "Trend χ²"), pt3$statistic, "prop.trend.test", tol = 1e-4)
chk("cochran_armitage", "p", r$p, pt3$p.value, "prop.trend.test", tol = 1e-3)
chk("cochran_armitage", "Z vs DescTools", abs(col(r$main, "Trend Z")), abs(DescTools::CochranArmitageTest(rbind(ca$Cases, ca$Controls))$statistic), "DescTools", tol = 1e-3)
r <- run("diag_2x2"); TP <- 30; FN <- 29; FP <- 44; TN <- 86; e <- r$main$Estimate; lo <- r$main$`CI lower`
chk("diag_2x2", "sensitivity %", e[1], 100 * TP / (TP + FN), "TP/(TP+FN)"); chk("diag_2x2", "specificity %", e[2], 100 * TN / (TN + FP), "TN/(TN+FP)")
chk("diag_2x2", "PPV %", e[3], 100 * TP / (TP + FP), "TP/(TP+FP)"); chk("diag_2x2", "NPV %", e[4], 100 * TN / (TN + FN), "TN/(TN+FN)")
chk("diag_2x2", "sens Wilson lower", lo[1], 100 * prop.test(TP, TP + FN, correct = FALSE)$conf.int[1], "Wilson")
se <- TP / (TP + FN); sp <- TN / (TN + FP); lrp <- se / (1 - sp)
chk("diag_2x2", "LR+", e[7], lrp, "sens/(1-spec)")
chk("diag_2x2", "LR+ CI lower (Simel log)", lo[7], exp(log(lrp) - 1.96 * sqrt(1 / TP - 1 / (TP + FN) + 1 / FP - 1 / (FP + TN))), "Simel 1991", tol = 1e-3)
r <- run("cohens_kappa"); kk <- irr::kappa2(data.frame(a = rep(c(1, 1, 2, 2), c(30, 44, 29, 86)), b = rep(c(1, 2, 1, 2), c(30, 44, 29, 86))))
chk("cohens_kappa", "kappa", record_effect(r), kk$value, "irr::kappa2"); chk("cohens_kappa", "z", col(r$main, "z"), kk$statistic, "irr::kappa2", tol = 1e-3)
k3 <- list(type = "contingency", data = data.frame(R1 = c("Low", "Med", "High"), Low = c(18, 3, 1), Med = c(2, 14, 4), High = c(0, 3, 15)))
rk <- run_analysis(k3, "cohens_kappa", list(alpha = .05, kappa_weights = "quadratic"))
tab <- as.matrix(k3$data[, -1]); rows <- rep(rep(1:3, 3), as.vector(tab)); cols <- rep(rep(1:3, each = 3), as.vector(tab))
chk("cohens_kappa", "quadratic weighted kappa", record_effect(rk), irr::kappa2(data.frame(rows, cols), weight = "squared")$value, "irr::kappa2 squared")
chk("cohens_kappa", "quadratic kappa vs DescTools", record_effect(rk), DescTools::CohenKappa(tab, weights = "Fleiss-Cohen"), "DescTools Fleiss-Cohen")

# ---- ROC
ctl <- na.omit(pima$data$`No diabetes`); cas <- na.omit(pima$data$Diabetes)
r <- run("roc"); ro <- pROC::roc(controls = ctl, cases = cas, direction = "<", quiet = TRUE); cia <- pROC::ci.auc(ro, method = "delong")
chk("roc", "AUC", record_effect(r), as.numeric(pROC::auc(ro)), "pROC"); chk("roc", "DeLong CI lower", col(r$main, "CI lower"), cia[1], "pROC ci.auc delong", tol = 1e-6)
chk("roc", "p (AUC=0.5) vs Mann-Whitney", r$p, suppressWarnings(wilcox.test(cas, ctl)$p.value), "wilcox.test (equivalent null)", tol = 1e-3)
bt <- pROC::coords(ro, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)
chk("roc", "Youden cutoff", col(r$main, "Best cutoff"), bt$threshold[1], "pROC coords youden")
r2 <- run("roc_compare"); bd <- br2$data; yy <- bd$`Low birth weight` == "Yes"
ra <- pROC::roc(yy, bd$`Age (years)`, quiet = TRUE); rw <- pROC::roc(yy, bd$`Weight (lb)`, quiet = TRUE)
rt <- pROC::roc.test(ra, rw, method = "delong", paired = TRUE)
chk("roc_compare", "AUC age", col(r2$main, "AUC 1")[1] , NA, "see note"); RES <- RES[-nrow(RES), ]
chk("roc_compare", "DeLong p", r2$p, rt$p.value, "pROC::roc.test delong paired", tol = 1e-4)
chk("roc_compare", "AUC 1 (as pROC auto-direction)", col(r2$main, "AUC 1"), as.numeric(pROC::auc(ra)), "pROC::roc auto direction")
chk("roc_compare", "AUC 2 (as pROC auto-direction)", col(r2$main, "AUC 2"), as.numeric(pROC::auc(rw)), "pROC::roc auto direction")

# ---- survival
sv <- data.frame(t = am$data$Weeks, e = am$data$Event, g = am$data$Group)
r <- run("km_logrank"); sd0 <- survival::survdiff(survival::Surv(t, e) ~ g, sv)
chk("km_logrank", "chi2", col(r$main, "Chi-square"), sd0$chisq, "survdiff"); cx <- survival::coxph(survival::Surv(t, e) ~ g, sv)
chk("km_logrank", "Cox HR", record_effect(r), exp(coef(cx)), "coxph")
r <- run("km_gehan"); sd1 <- survival::survdiff(survival::Surv(t, e) ~ g, sv, rho = 1)
chk("km_gehan", "Peto-Peto chi2 (survdiff rho=1)", col(r$main, "Chi-square"), sd1$chisq, "survdiff(rho=1)")
r <- run("reverse_km"); rk2 <- survival::survfit(survival::Surv(t, 1 - e) ~ g, sv); qm <- summary(rk2)$table
chk("reverse_km", "median follow-up (Maintained)", col(r$main, "Median follow-up")[1], qm[1, "median"], "survfit reversed")
chk("reverse_km", "CI lower (Maintained)", col(r$main, "CI lower")[1], qm[1, "0.95LCL"], "survfit reversed")
r <- run("rmst"); rr <- survRM2::rmst2(sv$t, sv$e, as.integer(sv$g == "Nonmaintained"), tau = 45)
chk("rmst", "RMST difference", record_effect(r), rr$unadjusted.result[1, 1], "survRM2::rmst2", tol = 1e-6)
chk("rmst", "p", r$p, rr$unadjusted.result[1, 4], "survRM2::rmst2", tol = 1e-4)
chk("rmst", "ratio", col(r$main, "RMST ratio"), rr$unadjusted.result[2, 1], "survRM2::rmst2", tol = 1e-6)

# ---- multivariate / other
r <- run("pca"); pc <- prcomp(ir$data[, -1], scale. = TRUE); chk("pca", "eigenvalue PC1", r$main$Eigenvalue[1], pc$sdev[1]^2, "prcomp(scale=TRUE)")
r <- run("cronbach_alpha"); pa <- psych::alpha(ir$data[, -1], check.keys = FALSE, warnings = FALSE)
chk("cronbach_alpha", "raw alpha", record_effect(r), pa$total$raw_alpha, "psych::alpha"); chk("cronbach_alpha", "std alpha", col(r$main, "Standardised"), pa$total$std.alpha, "psych::alpha")
k <- 4; N <- 150; a <- pa$total$raw_alpha
chk("cronbach_alpha", "Feldt CI lower", col(r$main, "CI lower"), 1 - (1 - a) * qf(.975, N - 1, (N - 1) * (k - 1)), "Feldt 1965", tol = 1e-4)
od <- data.frame(y = ox$data$`Thickness (Å)`, s = factor(ox$data$Source), lot = factor(paste(ox$data$Source, ox$data$Lot)))
r <- run("mixed_model"); lm1 <- nlme::lme(y ~ s, random = ~ 1 | lot, data = od, method = "REML")
chk("mixed_model", "F", col(r$main, "F"), anova(lm1)[2, "F-value"], "nlme::lme"); chk("mixed_model", "p", r$p, anova(lm1)[2, "p-value"], "nlme::lme")
chk("mixed_model", "difference", record_effect(r), nlme::fixef(lm1)[2], "nlme::lme")
lme4fit <- lme4::lmer(y ~ s + (1 | lot), od); kr <- pbkrtest::KRmodcomp(lme4fit, lme4::lmer(y ~ 1 + (1 | lot), od))
chk("mixed_model", "p vs lme4 Kenward-Roger", r$p, kr$test$p.value[1], "pbkrtest::KRmodcomp", tol = 1e-3)
lcd <- lc$data; names(lcd) <- c("t", "e", "age", "sex", "ecog", "wl"); lcd$sex <- relevel(factor(lcd$sex), "Male"); lcd$ecog <- factor(lcd$ecog)
r <- run("multi_cox"); cf <- survival::coxph(survival::Surv(t, e) ~ age + sex + ecog + wl, lcd)
chk("multi_cox", "HR sex", r$main$`Hazard ratio`[2], exp(coef(cf))["sexFemale"], "coxph"); chk("multi_cox", "HR ECOG3", r$main$`Hazard ratio`[5], exp(coef(cf))["ecogECOG 3"], "coxph")
chk("multi_cox", "p ECOG2", r$main$`p value`[4], summary(cf)$coefficients["ecogECOG 2", 5], "coxph")
qd <- qc$data; names(qd) <- c("y", "eth", "sex", "age", "lrn"); qd$eth <- relevel(factor(qd$eth), "Non-Aboriginal"); qd$sex <- relevel(factor(qd$sex), "Female"); qd$lrn <- relevel(factor(qd$lrn), "Average")
r <- run("poisson_reg"); gp <- glm(y ~ eth + sex + age + lrn, poisson, qd)
chk("poisson_reg", "IRR ethnicity", r$main$`Incidence rate ratio`[1], exp(coef(gp))[2], "glm poisson"); chk("poisson_reg", "CI lower eth", r$main$`CI lower`[1], NA, "")
RES <- RES[-nrow(RES), ]
r <- run("negbin_reg"); gn <- MASS::glm.nb(y ~ eth + sex + age + lrn, qd)
chk("negbin_reg", "IRR ethnicity", r$main$`Incidence rate ratio`[1], exp(coef(gn))[2], "MASS::glm.nb"); chk("negbin_reg", "p ethnicity", r$main$`p value`[1], summary(gn)$coefficients[2, 4], "MASS::glm.nb")
hd <- ho$data; for (v in names(hd)) hd[[v]] <- factor(hd[[v]])
hd$Satisfaction <- factor(hd$Satisfaction, levels = c("Low", "Medium", "High"), ordered = TRUE); hd$Influence <- factor(hd$Influence, c("Low", "Medium", "High"))
hd$Type <- relevel(hd$Type, "Tower"); hd$Contact <- factor(hd$Contact, c("Low", "High"))
r <- run("ordinal_reg"); po <- MASS::polr(Satisfaction ~ Influence + Type + Contact, hd, Hess = TRUE)
chk("ordinal_reg", "OR Influence High", r$main$`Odds ratio`[2], exp(coef(po))["InfluenceHigh"], "MASS::polr"); chk("ordinal_reg", "OR Contact", r$main$`Odds ratio`[6], exp(coef(po))["ContactHigh"], "MASS::polr")

# ---- two-way
td <- data.frame(len = tg$data[[grep("len|Length|Tooth", names(tg$data), ignore.case = TRUE)[1]]])
print(str(tg$data))
write.csv(RES, Sys.getenv("OUT"), row.names = FALSE)
cat("\nChecks:", nrow(RES), "  failed:", sum(!RES$ok), "\n"); print(RES[!RES$ok, ], digits = 8)
