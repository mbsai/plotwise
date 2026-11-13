# References ------------------------------------------------------------------------
# Every method, rule and explanation in Plotwise points to a standard source.
# Keys are short ids; REFS holds the full citation (Vancouver-like style).
# When you add a test or a rule, add its references here too.

REFS <- list(
  # Core textbooks (the "standard sources" the app's guidance follows)
  motulsky_ib    = "Motulsky H. Intuitive Biostatistics: A Nonmathematical Guide to Statistical Thinking. 4th ed. New York: Oxford University Press; 2018.",
  altman_psmr    = "Altman DG. Practical Statistics for Medical Research. London: Chapman & Hall; 1991.",
  kirkwood       = "Kirkwood BR, Sterne JAC. Essential Medical Statistics. 2nd ed. Oxford: Blackwell Science; 2003.",
  motulsky_fit   = "Motulsky H, Christopoulos A. Fitting Models to Biological Data Using Linear and Nonlinear Regression: A Practical Guide to Curve Fitting. New York: Oxford University Press; 2004.",
  collett        = "Collett D. Modelling Survival Data in Medical Research. 3rd ed. Boca Raton: CRC Press; 2015.",
  maxwell        = "Maxwell SE, Delaney HD, Kelley K. Designing Experiments and Analyzing Data: A Model Comparison Perspective. 3rd ed. New York: Routledge; 2018.",
  cohen1988      = "Cohen J. Statistical Power Analysis for the Behavioral Sciences. 2nd ed. Hillsdale, NJ: Lawrence Erlbaum; 1988.",
  hosmer         = "Hosmer DW, Lemeshow S, Sturdivant RX. Applied Logistic Regression. 3rd ed. Hoboken, NJ: Wiley; 2013.",
  # Choosing tests / assumptions
  shapiro        = "Shapiro SS, Wilk MB. An analysis of variance test for normality (complete samples). Biometrika. 1965;52:591-611.",
  brown_forsythe = "Brown MB, Forsythe AB. Robust tests for the equality of variances. J Am Stat Assoc. 1974;69:364-367.",
  rochon         = "Rochon J, Gondan M, Kieser M. To test or not to test: Preliminary assessment of normality when comparing two independent samples. BMC Med Res Methodol. 2012;12:81.",
  welch          = "Welch BL. The generalization of 'Student's' problem when several different population variances are involved. Biometrika. 1947;34:28-35.",
  delacre        = "Delacre M, Lakens D, Leys C. Why psychologists should by default use Welch's t-test instead of Student's t-test. Int Rev Soc Psychol. 2017;30(1):92-101.",
  # Nonparametric
  mann_whitney   = "Mann HB, Whitney DR. On a test of whether one of two random variables is stochastically larger than the other. Ann Math Stat. 1947;18:50-60.",
  wilcoxon       = "Wilcoxon F. Individual comparisons by ranking methods. Biometrics Bulletin. 1945;1:80-83.",
  kruskal        = "Kruskal WH, Wallis WA. Use of ranks in one-criterion variance analysis. J Am Stat Assoc. 1952;47:583-621.",
  friedman       = "Friedman M. The use of ranks to avoid the assumption of normality implicit in the analysis of variance. J Am Stat Assoc. 1937;32:675-701.",
  dunn           = "Dunn OJ. Multiple comparisons using rank sums. Technometrics. 1964;6:241-252.",
  # Multiple comparisons
  tukey_kramer   = "Kramer CY. Extension of multiple range tests to group means with unequal numbers of replications. Biometrics. 1956;12:307-310.",
  games_howell   = "Games PA, Howell JF. Pairwise multiple comparison procedures with unequal n's and/or variances: a Monte Carlo study. J Educ Stat. 1976;1:113-125.",
  holm           = "Holm S. A simple sequentially rejective multiple test procedure. Scand J Stat. 1979;6:65-70.",
  sidak          = "Šidák Z. Rectangular confidence regions for the means of multivariate normal distributions. J Am Stat Assoc. 1967;62:626-633.",
  emmeans        = "Lenth RV. emmeans: Estimated Marginal Means, aka Least-Squares Means. R package. https://CRAN.R-project.org/package=emmeans",
  # Bootstrap & permutation
  efron1979      = "Efron B. Bootstrap methods: another look at the jackknife. Ann Stat. 1979;7:1-26.",
  efron1987      = "Efron B. Better bootstrap confidence intervals. J Am Stat Assoc. 1987;82:171-185.",
  efron_tib      = "Efron B, Tibshirani RJ. An Introduction to the Bootstrap. New York: Chapman & Hall; 1993.",
  davison        = "Davison AC, Hinkley DV. Bootstrap Methods and their Application. Cambridge: Cambridge University Press; 1997.",
  hesterberg     = "Hesterberg TC. What teachers should know about the bootstrap: resampling in the undergraduate statistics curriculum. Am Stat. 2015;69:371-386.",
  phipson        = "Phipson B, Smyth GK. Permutation p-values should never be zero: calculating exact p-values when permutations are randomly drawn. Stat Appl Genet Mol Biol. 2010;9:Article 39.",
  ho2019         = "Ho J, Tumkaya T, Aryal S, Choi H, Claridge-Chang A. Moving beyond P values: data analysis with estimation graphics. Nat Methods. 2019;16:565-566.",
  boot_pkg       = "Canty A, Ripley B. boot: Bootstrap R (S-Plus) Functions. R package. https://CRAN.R-project.org/package=boot",
  # Effect sizes
  tomczak        = "Tomczak M, Tomczak E. The need to report effect size estimates revisited. An overview of some recommended measures of effect size. Trends Sport Sci. 2014;21(1):19-25.",
  # Categorical
  cochran        = "Cochran WG. Some methods for strengthening the common χ² tests. Biometrics. 1954;10:417-451.",
  # Survival
  kaplan_meier   = "Kaplan EL, Meier P. Nonparametric estimation from incomplete observations. J Am Stat Assoc. 1958;53:457-481.",
  mantel         = "Mantel N. Evaluation of survival data and two new rank order statistics arising in its consideration. Cancer Chemother Rep. 1966;50:163-170.",
  cox            = "Cox DR. Regression models and life-tables. J R Stat Soc Series B. 1972;34:187-220.",
  grambsch       = "Grambsch PM, Therneau TM. Proportional hazards tests and diagnostics based on weighted residuals. Biometrika. 1994;81:515-526.",
  schemper       = "Schemper M, Smith TL. A note on quantifying follow-up in studies of failure time. Control Clin Trials. 1996;17:343-346.",
  schoenfeld     = "Schoenfeld DA. Sample-size formula for the proportional-hazards regression model. Biometrics. 1983;39:499-503.",
  survival_pkg   = "Therneau TM. A Package for Survival Analysis in R. R package 'survival'. https://CRAN.R-project.org/package=survival",
  # ROC
  hanley         = "Hanley JA, McNeil BJ. The meaning and use of the area under a receiver operating characteristic (ROC) curve. Radiology. 1982;143:29-36.",
  delong         = "DeLong ER, DeLong DM, Clarke-Pearson DL. Comparing the areas under two or more correlated receiver operating characteristic curves: a nonparametric approach. Biometrics. 1988;44:837-845.",
  youden         = "Youden WJ. Index for rating diagnostic tests. Cancer. 1950;3:32-35.",
  proc           = "Robin X, Turck N, Hainard A, et al. pROC: an open-source package for R and S+ to analyze and compare ROC curves. BMC Bioinformatics. 2011;12:77.",
  # PCA
  jolliffe       = "Jolliffe IT, Cadima J. Principal component analysis: a review and recent developments. Philos Trans R Soc A. 2016;374:20150202.",
  kaiser         = "Kaiser HF. The application of electronic computers to factor analysis. Educ Psychol Meas. 1960;20:141-151.",
  # Sample size (Arifin's calculator and the methods it implements)
  arifin_ssc     = "Arifin WN. Sample size calculator (web) [Internet]. Available from: https://wnarifin.github.io/ssc_web.html",
  arifin2013     = "Arifin WN. Introduction to sample size calculation. Educ Med J. 2013;5(2):e89-e96.",
  arifin2014     = "Arifin WN. Calculating standard deviation of difference for determination of sample size for planned paired t-test analysis. Educ Med J. 2014;6(2):e62-e64.",
  arifin2018     = "Arifin WN. A web-based sample size calculator for reliability studies. Educ Med J. 2018;10(3):67-76.",
  arifin_zahiruddin2017 = "Arifin WN, Zahiruddin WM. Sample size calculation in animal studies using resource equation approach. Malays J Med Sci. 2017;24(5):101-105.",
  naing2003      = "Naing NN. Determination of sample size. Malays J Med Sci. 2003;10(2):84-86.",
  naing2011      = "Naing NN. A practical guide on determination of sample size in health sciences research. Kelantan: Pustaka Aman Press; 2011.",
  machin2009     = "Machin D, Campbell MJ, Tan SB, Tan SH. Sample Size Tables for Clinical Studies. 3rd ed. Chichester: Wiley-Blackwell; 2009.",
  moinester2014  = "Moinester M, Gottfried R. Sample size estimation for correlations with pre-specified confidence interval. Quant Methods Psychol. 2014;10(2):124-130.",
  buderer1996    = "Buderer NM. Statistical methodology: I. Incorporating the prevalence of disease into the sample size calculation for sensitivity and specificity. Acad Emerg Med. 1996;3(9):895-900.",
  zhou2011       = "Zhou XH, Obuchowski NA, McClish DK. Statistical Methods in Diagnostic Medicine. 2nd ed. Hoboken, NJ: Wiley; 2011.",
  peduzzi1996    = "Peduzzi P, Concato J, Kemper E, Holford TR, Feinstein AR. A simulation study of the number of events per variable in logistic regression analysis. J Clin Epidemiol. 1996;49(12):1373-1379.",
  concato1995    = "Concato J, Peduzzi P, Holford TR, Feinstein AR. Importance of events per independent variable in proportional hazards analysis. I. Background, goals, and general strategy. J Clin Epidemiol. 1995;48(12):1495-1501.",
  peduzzi1995    = "Peduzzi P, Concato J, Feinstein AR, Holford TR. Importance of events per independent variable in proportional hazards regression analysis. II. Accuracy and precision of regression estimates. J Clin Epidemiol. 1995;48(12):1503-1510.",
  vittinghoff2007 = "Vittinghoff E, McCulloch CE. Relaxing the rule of ten events per variable in logistic and Cox regression. Am J Epidemiol. 2007;165(6):710-718.",
  walter1998     = "Walter SD, Eliasziw M, Donner A. Sample size and optimal designs for reliability studies. Stat Med. 1998;17:101-110.",
  bonett2002icc  = "Bonett DG. Sample size requirements for estimating intraclass correlations with desired precision. Stat Med. 2002;21(9):1331-1335.",
  bonett2002alpha = "Bonett DG. Sample size requirements for testing and estimating coefficient alpha. J Educ Behav Stat. 2002;27(4):335-340.",
  donner1992     = "Donner A, Eliasziw M. A goodness-of-fit approach to inference procedures for the kappa statistic: confidence interval construction, significance-testing and sample size estimation. Stat Med. 1992;11:1511-1519.",
  shoukri2004    = "Shoukri MM, Asyali MH, Donner A. Sample size requirements for the design of reliability study: review and new results. Stat Methods Med Res. 2004;13:1-21.",
  mead1988       = "Mead R. The Design of Experiments: Statistical Principles for Practical Applications. Cambridge: Cambridge University Press; 1988.",
  charan2013     = "Charan J, Kantharia ND. How to calculate sample size in animal studies? J Pharmacol Pharmacother. 2013;4(4):303-306.",
  # Interpretation & reporting
  asa_p          = "Wasserstein RL, Lazar NA. The ASA statement on p-values: context, process, and purpose. Am Stat. 2016;70:129-133.",
  altman_bland_sd = "Altman DG, Bland JM. Standard deviations and standard errors. BMJ. 2005;331:903.",
  cole2015       = "Cole TJ. Too many digits: the presentation of numerical data. Arch Dis Child. 2015;100:608-609.",
  apa7           = "American Psychological Association. Publication Manual of the American Psychological Association. 7th ed. Washington, DC: APA; 2020.",
  nejm2019       = "Harrington D, D'Agostino RB Sr, Gatsonis C, et al. New guidelines for statistical reporting in the Journal. N Engl J Med. 2019;381:285-286.",
  graphpad_p     = "GraphPad Software. How to report P values in journals (FAQ 1885). https://www.graphpad.com/support/faq/how-to-report-p-values-in-journals",
  wong_colour    = "Wong B. Points of view: Color blindness. Nat Methods. 2011;8:441.",
  r_core         = "R Core Team. R: A Language and Environment for Statistical Computing. Vienna: R Foundation for Statistical Computing. https://www.R-project.org/"
)

#' Which references support each analysis (method papers first, then a textbook).
TEST_REFS <- list(
  describe = c("altman_bland_sd", "shapiro", "altman_psmr"),
  one_sample_t = c("altman_psmr", "motulsky_ib"),
  one_sample_wilcox = c("wilcoxon", "altman_psmr"),
  welch_t = c("welch", "delacre", "cohen1988", "motulsky_ib"),
  student_t = c("altman_psmr", "cohen1988", "motulsky_ib"),
  mann_whitney = c("mann_whitney", "tomczak", "altman_psmr"),
  paired_t = c("altman_psmr", "cohen1988", "motulsky_ib"),
  wilcoxon_paired = c("wilcoxon", "tomczak", "altman_psmr"),
  anova = c("tukey_kramer", "cohen1988", "maxwell"),
  welch_anova = c("welch", "games_howell", "maxwell"),
  kruskal = c("kruskal", "dunn", "holm", "tomczak"),
  rm_anova = c("maxwell", "holm"),
  friedman = c("friedman", "holm", "tomczak"),
  pearson = c("altman_psmr", "cohen1988"),
  spearman = c("altman_psmr", "cohen1988"),
  linreg = c("altman_psmr", "motulsky_fit"),
  chisq = c("cochran", "cohen1988", "kirkwood"),
  fisher = c("cochran", "kirkwood"),
  twoway_anova = c("maxwell", "sidak", "emmeans"),
  twoway_log = c("maxwell", "sidak", "emmeans", "altman_psmr"),
  km_logrank = c("kaplan_meier", "mantel", "cox", "grambsch", "collett", "survival_pkg"),
  km_gehan = c("kaplan_meier", "cox", "grambsch", "collett", "survival_pkg"),
  reverse_km = c("schemper", "kaplan_meier"),
  dose_response = c("motulsky_fit"),
  roc = c("hanley", "delong", "youden", "hosmer", "proc"),
  pca = c("jolliffe", "kaiser"),
  boot_diff = c("efron1979", "efron1987", "efron_tib", "davison", "hesterberg", "phipson", "ho2019", "boot_pkg"),
  boot_cor = c("efron1979", "efron1987", "efron_tib", "davison", "phipson", "boot_pkg")
)

#' References for the test-choice rules (advisor) and planning tools.
ADVISOR_REFS <- c("motulsky_ib", "altman_psmr", "kirkwood", "rochon", "delacre", "brown_forsythe")

#' Glossary term -> references
GLOSSARY_REFS <- list(
  "p value" = c("asa_p", "motulsky_ib"),
  "95% CI" = c("altman_psmr", "motulsky_ib"),
  "SD vs SEM" = c("altman_bland_sd"),
  "Normal distribution" = c("altman_psmr", "rochon"),
  "Paired data" = c("altman_psmr"),
  "Effect size" = c("cohen1988", "tomczak"),
  "Multiple comparisons" = c("holm", "maxwell"),
  "Power" = c("cohen1988", "motulsky_ib"),
  "Nonparametric test" = c("altman_psmr", "motulsky_ib"),
  "Interaction" = c("maxwell"),
  "Censoring" = c("collett", "kaplan_meier"),
  "Hazard ratio" = c("cox", "collett"),
  "EC50 / IC50" = c("motulsky_fit"),
  "AUC (ROC)" = c("hanley", "hosmer"),
  "PCA" = c("jolliffe"),
  "Bootstrap" = c("efron_tib", "hesterberg"),
  "Permutation test" = c("phipson", "davison"),
  "Estimation plot" = c("ho2019")
)

#' Thresholds and rules of thumb used by the app, with where each one comes from.
#' "Plotwise convention" means a pragmatic default with no single authoritative source.
RULES_OF_THUMB <- data.frame(
  Rule = c(
    "Significance level α = 0.05 by default",
    "Choose parametric vs nonparametric from a Shapiro-Wilk pre-test (p > 0.05 = treat as normal)",
    "Welch's t test by default for two independent groups",
    "Welch's ANOVA when Brown-Forsythe p ≤ 0.05",
    "Fisher's exact test for 2×2 tables or when any expected count < 5",
    "Cohen's d: 0.2 small, 0.5 medium, 0.8 large; r: 0.1 / 0.3 / 0.5; η²: 0.01 / 0.06 / 0.14",
    "AUC: 0.7–0.8 acceptable, 0.8–0.9 excellent, ≥ 0.9 outstanding",
    "Keep principal components with eigenvalue > 1",
    "Log-rank sample size: events = 4(zα + zβ)² / (ln HR)² for 1:1 allocation",
    "Median follow-up by reverse Kaplan-Meier",
    "Power target 80%",
    "Log-transform for two-way ANOVA when residuals are non-normal and data are positive with skewness > 0.5",
    "Warn when a group has < 5 values, < 5 events, < 20 per ROC group, < 6 doses, or < 5 rows per PCA variable",
    "Okabe-Ito colour-blind-safe palette",
    "Bootstrap: 2000 resamples by default, BCa intervals (percentile if BCa cannot be computed)",
    "Permutation p = (b + 1) / (m + 1) with m = 9999 permutations",
    "Bootstrap sample size: < 5 per group not allowed; 5\u20139 rough only; 10\u201334 usable; \u2265 35 reliable",
    "Means, SDs, medians and CIs: one more decimal place than the raw data",
    "Test statistics, correlations and effect sizes: 2 decimals",
    "p values: exact to 2\u20133 decimals; below 0.001 written as < .001 (APA) / <0.001 (NEJM); never 'p = 0.000'"),
  Source = c(
    "Convention; see ASA statement (Wasserstein & Lazar 2016)",
    "Common practice (Motulsky 2018); debated — Rochon et al. 2012 show it is acceptable overall but formally imperfect",
    "Delacre et al. 2017; Welch 1947",
    "Brown & Forsythe 1974; Maxwell et al. 2018",
    "Cochran 1954; Kirkwood & Sterne 2003",
    "Cohen 1988",
    "Hosmer, Lemeshow & Sturdivant 2013",
    "Kaiser 1960 (Jolliffe & Cadima 2016 discuss alternatives)",
    "Schoenfeld 1983; Collett 2015",
    "Schemper & Smith 1996",
    "Cohen 1988",
    "Plotwise convention (log-transforming right-skewed positive data: Altman 1991)",
    "Plotwise convention (pragmatic warnings, not hard rules)",
    "Wong 2011",
    "Efron 1987; Efron & Tibshirani 1993; Davison & Hinkley 1997",
    "Phipson & Smyth 2010",
    "Plotwise convention based on Hesterberg 2015 (percentile intervals too narrow in small samples; better than t from n \u2248 35 in his skewed example) and Davison & Hinkley 1997",
    "Widely used journal convention (no formal consensus); avoid spurious precision (Cole 2015)",
    "APA 7th ed. (2020)",
    "APA 7th ed. (2020); NEJM guidelines (Harrington et al. 2019; as summarised by GraphPad FAQ 1885)"),
  stringsAsFactors = FALSE
)

cite <- function(keys) unname(unlist(REFS[keys[keys %in% names(REFS)]]))

#' Plain-text reference list for a result (used on screen and in Excel export)
result_refs <- function(res) {
  keys <- TEST_REFS[[res$test]] %||% character()
  cite(unique(c(keys, "r_core")))
}
