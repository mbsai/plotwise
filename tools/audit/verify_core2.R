.libPaths(c(Sys.getenv("REFLIB"), .libPaths()))
source(Sys.getenv("SETUP"))
RES <- data.frame(analysis = character(), quantity = character(), plotwise = numeric(), reference = numeric(), ref_source = character(), ok = logical(), stringsAsFactors = FALSE)
chk <- function(a, q, got, ref, src, tol = 1e-6) { got <- as.numeric(got)[1]; ref <- as.numeric(ref)[1]
  ok <- if (is.na(got) && is.na(ref)) TRUE else if (is.na(got) || is.na(ref)) FALSE else abs(got - ref) <= tol * max(1, abs(ref))
  RES[nrow(RES) + 1, ] <<- list(a, q, got, ref, src, ok) }

# describe
r <- run("describe"); d <- r$descriptives; ctrl <- pg$data$Control
print(names(d))
chk("describe", "SEM (Control)", d[[grep("SEM", names(d))[1]]][1], sd(ctrl) / sqrt(10), "sd/sqrt(n)")
chk("describe", "95% CI lower (Control)", d[[grep("lower", names(d), ignore.case = TRUE)[1]]][1], t.test(ctrl)$conf.int[1], "t.test", tol = 1e-4)

# two-way ANOVA (balanced; Type III with sum contrasts)
td <- data.frame(y = tg$data[[3]], A = factor(tg$data[[1]]), B = factor(tg$data[[2]]))
options(contrasts = c("contr.sum", "contr.poly"))
r <- run("twoway_anova"); a3 <- car::Anova(lm(y ~ A * B, td), type = 3)
chk("twoway_anova", "F interaction", r$main$F[3], a3["A:B", "F value"], "car::Anova type 3")
chk("twoway_anova", "partial eta2 dose", r$main[[grep("Partial", names(r$main))]][2], a3["B", "Sum Sq"] / (a3["B", "Sum Sq"] + a3["Residuals", "Sum Sq"]), "SS/(SS+SSres)")
em <- emmeans::emmeans(lm(y ~ A * B, td), ~ B | A); pr <- summary(emmeans::contrast(em, "pairwise"), by = NULL, adjust = "sidak", infer = TRUE)
chk("twoway_anova", "Sidak p (OJ 1 vs 2)", r$posthoc$p_adj[6], pr$p.value[6], "emmeans sidak, family of 6")
chk("twoway_anova", "Sidak p by hand (OJ 1 vs 2)", r$posthoc$p_adj[6], 1 - (1 - summary(emmeans::contrast(em, "pairwise"), by = NULL, adjust = "none")$p.value[6])^6, "1-(1-p)^6")
r <- run("twoway_log"); a3l <- car::Anova(lm(log10(y) ~ A * B, td), type = 3); a3e <- car::Anova(lm(log(y) ~ A * B, td), type = 3)
chk("twoway_log", "F interaction (log10)", r$main$F[3], a3l["A:B", "F value"], "car::Anova log10")
chk("twoway_log", "SS supplement (which log?) log10", r$main$SS[1], a3l["A", "Sum Sq"], "log10 SS")

# two-way RM / mixed (Diet between, Age within)
cd <- data.frame(y = cm$data[[3]], diet = factor(cm$data$Diet), age = factor(cm$data$Age), id = factor(paste(cm$data$Diet, cm$data$Chick)))
r <- run("twoway_rm"); at <- rstatix::anova_test(cd, dv = y, wid = id, between = diet, within = age)
gg <- rstatix::get_anova_table(at, correction = "GG")
chk("twoway_rm", "F age", r$main$F[2], gg$F[gg$Effect == "age"], "rstatix mixed ANOVA", tol = 1e-3)
chk("twoway_rm", "F interaction", r$main$F[3], gg$F[gg$Effect == "diet:age"], "rstatix mixed ANOVA", tol = 1e-3)
chk("twoway_rm", "GG DFd interaction", r$main$DFd[3], gg$DFd[gg$Effect == "diet:age"], "rstatix GG", tol = 1e-2)
chk("twoway_rm", "F diet (between)", r$main$F[1], gg$F[gg$Effect == "diet"], "rstatix", tol = 1e-3)
options(contrasts = c("contr.treatment", "contr.poly"))

# dose-response: 4PL on log10(x), bottom fixed at 0
dr <- data.frame(x = pu$data[[1]], y = pu$data$Treated); dr <- dr[!is.na(dr$y), ]
r <- run("dose_response")
fit <- drc::drm(y ~ x, data = dr, fct = drc::LL.4(fixed = c(NA, 0, NA, NA)))
cf <- coef(fit)
chk("dose_response", "EC50 (Treated)", r$main$`EC50 / IC50`[1], cf["e:(Intercept)"], "drc::drm LL.4 c=0", tol = 1e-3)
chk("dose_response", "Top (Treated)", r$main$Top[1], cf["d:(Intercept)"], "drc::drm LL.4 c=0", tol = 1e-3)
chk("dose_response", "Hill slope (Treated)", r$main$`Hill slope`[1], -cf["b:(Intercept)"], "drc (b = -Hill)", tol = 1e-3)
nl <- nls(y ~ top / (1 + 10^((le - log10(x)) * h)), dr, start = list(top = 200, le = -1, h = 1))
chk("dose_response", "logEC50 vs nls", r$main$LogEC50[1], coef(nl)["le"], "nls", tol = 1e-3)
ci <- confint.default(nl)["le", ]
chk("dose_response", "EC50 CI lower (Wald on logEC50)", r$main$`CI lower`[1], 10^(coef(nl)["le"] - qt(.975, df.residual(nl)) * summary(nl)$coefficients["le", 2]), "10^(logEC50 - t*SE)", tol = 1e-3)

# bootstrap (different RNG stream: compare within Monte Carlo error)
pg2d <- pg2$data
r <- run("boot_diff"); set.seed(11)
b <- boot::boot(data.frame(y = c(pg2d[[2]], pg2d[[1]]), g = rep(1:2, each = 10)), function(d, i) { d <- d[i, ]; mean(d$y[d$g == 1]) - mean(d$y[d$g == 2]) }, R = 2000, strata = rep(1:2, each = 10))
bc <- boot::boot.ci(b, type = "bca")$bca[4:5]
chk("boot_diff", "BCa lower (MC tolerance 0.05)", r$main$`CI lower`, bc[1], "boot::boot.ci BCa (stratified)", tol = 0.05)
chk("boot_diff", "BCa upper (MC tolerance 0.05)", r$main$`CI upper`, bc[2], "boot::boot.ci BCa", tol = 0.05)

# volcano
mt <- example_table("metabolites"); rv <- run_analysis(mt, "volcano", list(alpha = .05))
print(head(rv$main)); str(mt$data[, 1:4])
write.csv(RES, Sys.getenv("OUT"), row.names = FALSE)
cat("\nChecks:", nrow(RES), " failed:", sum(!RES$ok), "\n"); print(RES[!RES$ok, ], digits = 8)
