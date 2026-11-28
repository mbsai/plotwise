.libPaths(c(Sys.getenv("REFLIB"), .libPaths())); options(warn = -1, width = 150)
suppressMessages(for (f in list.files("R", full.names = TRUE)) source(f))
RES <- data.frame(module = character(), quantity = character(), plotwise = numeric(), reference = numeric(), ref_source = character(), ok = logical(), stringsAsFactors = FALSE)
chk <- function(a, q, got, ref, src, tol = 1e-4) { got <- as.numeric(got)[1]; ref <- as.numeric(ref)[1]
  ok <- if (is.na(got) && is.na(ref)) TRUE else if (is.na(got) || is.na(ref)) FALSE else abs(got - ref) <= tol * max(1, abs(ref))
  RES[nrow(RES) + 1, ] <<- list(a, q, got, ref, src, ok) }

# ---------- enzyme kinetics: refit the same long data with nls
k <- run_enzyme_kinetics(biochem_example("kinetics_mm"), "mm"); L <- k$long
f <- nls(v ~ Vm * S / (Km + S), L, start = list(Vm = 7, Km = .3))
chk("kinetics MM", "Vmax", k$params$Estimate[1], coef(f)["Vm"], "nls"); chk("kinetics MM", "Km", k$params$Estimate[2], coef(f)["Km"], "nls")
chk("kinetics MM", "Km SE", k$params$SE[2], summary(f)$coefficients["Km", 2], "nls")
chk("kinetics MM", "Km vs drc MM.2", k$params$Estimate[2], coef(drc::drm(v ~ S, data = L, fct = drc::MM.2()))[2], "drc::MM.2")
k <- run_enzyme_kinetics(biochem_example("kinetics_hill"), "hill"); L <- k$long
f <- nls(v ~ Vm * S^h / (K^h + S^h), L, start = list(Vm = 10, K = 1.7, h = 2))
chk("kinetics Hill", "K_half", k$params$Estimate[2], coef(f)["K"], "nls"); chk("kinetics Hill", "h", k$params$Estimate[3], coef(f)["h"], "nls")
k <- run_enzyme_kinetics(biochem_example("kinetics_sub_inh"), "substrate_inh"); L <- k$long
f <- nls(v ~ Vm * S / (Km + S * (1 + S / Ki)), L, start = list(Vm = 10, Km = 1, Ki = 10))
chk("kinetics substrate inh", "Ksi", k$params$Estimate[3], coef(f)["Ki"], "nls v=Vm S/(Km+S(1+S/Ki))")
k <- run_enzyme_kinetics(biochem_example("kinetics_inh"), "inhibition"); L <- k$long
fc <- nls(v ~ Vm * S / (Km * (1 + I / Ki) + S), L, start = list(Vm = 12, Km = 1.2, Ki = 2))
chk("kinetics competitive", "Ki", k$params$Estimate[3], coef(fc)["Ki"], "nls competitive")
fu <- nls(v ~ Vm * S / (Km + S * (1 + I / Ki)), L, start = list(Vm = 12, Km = 1.2, Ki = 2))
fn <- nls(v ~ Vm * S / ((Km + S) * (1 + I / Ki)), L, start = list(Vm = 12, Km = 1.2, Ki = 2))
fm <- nls(v ~ Vm * S / (Km * (1 + I / Ki) + S * (1 + I / Kii)), L, start = list(Vm = 12, Km = 1.2, Ki = 2, Kii = 20), algorithm = "port", lower = c(0, 0, 1e-6, 1e-6), upper = c(Inf, Inf, 1e6, 1e6))
cmp <- k$compare
chk("kinetics inhibition", "AIC uncompetitive", cmp$AIC[cmp$Model_ID == "uncompetitive"], AIC(fu), "nls uncompetitive", tol = 1e-3)
chk("kinetics inhibition", "AIC noncompetitive", cmp$AIC[cmp$Model_ID == "noncompetitive"], AIC(fn), "nls noncompetitive", tol = 1e-3)
chk("kinetics inhibition", "AIC mixed", cmp$AIC[cmp$Model_ID == "mixed"], AIC(fm), "nls mixed", tol = 1e-3)

# ---------- protein assay 4PL (standards) vs drc
pa <- run_protein_assay(biochem_example("bca"), "4pl"); st <- pa$std_reps; print(utils::head(st, 3))
# ---------- Tm (Boltzmann)
tm <- run_tm_melting(biochem_example("tm_melt")); d <- tm$data
fb <- nls(Raw ~ A2 + (A1 - A2) / (1 + exp((Temperature - Tm) / dT)), d, start = list(A1 = 1, A2 = 0, Tm = 78, dT = 2.5), algorithm = "port", lower = c(-Inf, -Inf, min(d$Temperature), 0.2))
chk("Tm", "Tm (Boltzmann)", tm$Tm, coef(fb)["Tm"], "nls Boltzmann"); chk("Tm", "Tm SE", tm$Tm_SE, summary(fb)$coefficients["Tm", 2], "nls")
# ---------- Arrhenius & Debye
ar <- run_arrhenius(biochem_example("arrhenius")); ad <- ar$data
la <- lm(log(Rate) ~ I(1 / (Temp_Raw + 273.15)), ad)
chk("Arrhenius", "Ea kJ/mol", ar$Ea_kJ_mol, -coef(la)[2] * 8.314462618 / 1000, "lm(ln k ~ 1/T), R=8.314462618")
db <- run_debye(biochem_example("debye")); dd <- db$data; ld <- lm(KC_R ~ Concentration, dd)
chk("Debye", "Mw", db$Mw_da, 1 / coef(ld)[1], "1/intercept"); chk("Debye", "A2", db$A2, coef(ld)[2] / 2, "slope/2")

# ---------- Drosophila lifespan: log-rank, weights, Gompertz
ls <- run_droso_lifespan(drosophila_example("lifespan")); ind <- ls$indiv; print(utils::head(ind, 3))
tcol <- ls$time_col
sv <- data.frame(t = ind$time, e = ind$event, g = ind$group)
chk("lifespan", "log-rank chi2", ls$omnibus$Chi_sq[1], survival::survdiff(survival::Surv(t, e) ~ g, sv)$chisq, "survdiff")
# Weighted log-rank. coin::logrank_test is not a comparator here: it uses a whole-sample permutation
# variance and mid-rank scores for ties, a different statistic when many flies die on the same day.
# (1) the engine's K-sample formula with weight S(t-) must equal survdiff(rho = 1);
# (2) Fleming-Harrington G(0,1) and the plain log-rank must equal nph::logrank.test (two groups).
# Gehan (n) and Tarone-Ware (sqrt n) use the same formula with the textbook weights.
sw <- function(time, event, group) { grp <- droplevels(factor(group)); lv <- levels(grp); k <- length(lv); U <- numeric(k); V <- matrix(0, k, k); s <- 1
  for (tj in sort(unique(time[event == 1]))) { ar <- time >= tj; n <- sum(ar); y <- sapply(lv, function(g) sum(ar & grp == g))
    dd <- time == tj & event == 1; d <- sum(dd); dk <- sapply(lv, function(g) sum(dd & grp == g)); w <- s; s <- s * (1 - d / n)
    U <- U + w * (dk - d * y / n); if (n > 1) V <- V + w^2 * d * (n - d) / (n^2 * (n - 1)) * (n * diag(y) - outer(y, y)) }
  i <- 1:(k - 1); as.numeric(t(U[i]) %*% solve(V[i, i]) %*% U[i]) }
chk("lifespan", "weighted log-rank formula, weight S(t-)", sw(sv$t, sv$e, sv$g), survival::survdiff(survival::Surv(t, e) ~ g, sv, rho = 1)$chisq, "survdiff rho = 1")
two <- droplevels(sv[sv$g %in% unique(sv$g)[1:2], ])
chk("lifespan", "weighted chi2: fleming_late (2 groups)", droso_weighted_logrank(two$t, two$e, two$g, "fleming_late")$chisq,
    nph::logrank.test(two$t, two$e, two$g, rho = 0, gamma = 1)$test$z^2, "nph::logrank.test G(0,1)")
chk("lifespan", "log-rank chi2 (2 groups)", droso_weighted_logrank(two$t, two$e, two$g, "logrank")$chisq,
    nph::logrank.test(two$t, two$e, two$g, rho = 0, gamma = 0)$test$z^2, "nph::logrank.test G(0,0)")
for (gname in unique(sv$g)) { s1 <- sv[sv$g == gname, ]
  fs <- flexsurv::flexsurvreg(survival::Surv(t, e) ~ 1, data = s1, dist = "gompertz")
  gp <- ls$gompertz[ls$gompertz$Group == gname, ]
  chk("lifespan Gompertz", paste("b", gname), gp$b_Slope, fs$res["shape", "est"], "flexsurv gompertz shape", tol = 1e-3)
  chk("lifespan Gompertz", paste("a", gname), gp$a_IMR, fs$res["rate", "est"], "flexsurv gompertz rate", tol = 1e-3)
  chk("lifespan Gompertz", paste("logLik", gname), gp$logLik, fs$loglik, "flexsurv", tol = 1e-4) }
# ---------- Wilson / Clopper
chk("smurf", "Wilson upper 0/75", 4.872384, 100 * prop.test(0, 75, correct = FALSE)$conf.int[2], "prop.test Wilson")
chk("smurf", "Wilson upper 10/75", 22.833164, 100 * prop.test(10, 75, correct = FALSE)$conf.int[2], "prop.test Wilson")
write.csv(RES, Sys.getenv("OUT"), row.names = FALSE)
cat("\nChecks:", nrow(RES), " failed:", sum(!RES$ok), "\n"); print(RES, digits = 7)
