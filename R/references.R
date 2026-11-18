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
  # qPCR (MIQE 2.0 module)
  bustin2025     = "Bustin SA, Ruijter JM, van den Hoff MJB, Kubista M, Pfaffl MW, Shipley GL, et al. MIQE 2.0: revision of the Minimum Information for Publication of Quantitative Real-Time PCR Experiments guidelines. Clin Chem. 2025;71(6):634-651. doi:10.1093/clinchem/hvaf043",
  bustin2009     = "Bustin SA, Benes V, Garson JA, Hellemans J, Huggett J, Kubista M, et al. The MIQE guidelines: minimum information for publication of quantitative real-time PCR experiments. Clin Chem. 2009;55:611-622.",
  hellemans2007  = "Hellemans J, Mortier G, De Paepe A, Speleman F, Vandesompele J. qBase relative quantification framework and software for management and automated analysis of real-time quantitative PCR data. Genome Biol. 2007;8:R19.",
  vandesompele2002 = "Vandesompele J, De Preter K, Pattyn F, Poppe B, Van Roy N, De Paepe A, Speleman F. Accurate normalization of real-time quantitative RT-PCR data by geometric averaging of multiple internal control genes. Genome Biol. 2002;3:research0034.",
  ruijter2021    = "Ruijter JM, Barnewall RJ, Marsh IB, Szentirmay AN, Quinn JC, van Houdt R, et al. Efficiency correction is required for accurate quantitative PCR analysis and reporting. Clin Chem. 2021;67:829-842.",
  ruiz2021       = "Ruiz-Villalba A, Ruijter JM, van den Hoff MJB. Use and misuse of Cq in qPCR data analysis and reporting. Life. 2021;11:496.",
  pfaffl2001     = "Pfaffl MW. A new mathematical model for relative quantification in real-time RT-PCR. Nucleic Acids Res. 2001;29:e45.",
  livak2001      = "Livak KJ, Schmittgen TD. Analysis of relative gene expression data using real-time quantitative PCR and the 2(-Delta Delta C(T)) method. Methods. 2001;25:402-408.",
  forootan2017   = "Forootan A, Sj\u00F6back R, Bj\u00F6rkman J, Sj\u00F6green B, Linz L, Kubista M. Methods to determine limit of detection and limit of quantification in quantitative real-time PCR (qPCR). Biomol Detect Quantif. 2017;12:1-6.",
  taylor2019     = "Taylor SC, Nadeau K, Abbasi M, Lachance C, Nguyen M, Fenrich J. The ultimate qPCR experiment: producing publication quality, reproducible data the first time. Trends Biotechnol. 2019;37:761-774.",
  lefever2009    = "Lefever S, Hellemans J, Pattyn F, Przybylski DR, Taylor C, Geurts R, et al. RDML: structured language and reporting guidelines for real-time quantitative PCR data. Nucleic Acids Res. 2009;37:2065-2069.",
  untergasser2023 = "Untergasser A, Hellemans J, Pfaffl MW, Ruijter JM, van den Hoff MJB. Disclosing quantitative RT-PCR raw data during manuscript submission: a call for action. Mol Oncol. 2023;17:1713-1717.",
  dunnett1955    = "Dunnett CW. A multiple comparison procedure for comparing several treatments with a control. J Am Stat Assoc. 1955;50:1096-1121.",
  draper_smith   = "Draper NR, Smith H. Applied Regression Analysis. 3rd ed. New York: Wiley; 1998.",
  # Batch correction
  johnson2007    = "Johnson WE, Li C, Rabinovic A. Adjusting batch effects in microarray expression data using empirical Bayes methods. Biostatistics. 2007;8:118-127.",
  leek2010       = "Leek JT, Scharpf RB, Bravo HC, Simcha D, Langmead B, Johnson WE, et al. Tackling the widespread and critical impact of batch effects in high-throughput data. Nat Rev Genet. 2010;11:733-739.",
  nygaard2016    = "Nygaard V, R\u00F8dland EA, Hovig E. Methods that remove batch effects while retaining group differences may lead to exaggerated confidence in downstream analyses. Biostatistics. 2016;17:29-39.",
  yu2023         = "Yu Y, Zhang N, Mai Y, Ren L, Chen Q, Cao Z, et al. Correcting batch effects in large-scale multiomics studies using a reference-material-based ratio method. Genome Biol. 2023;24:201.",
  ritchie2015    = "Ritchie ME, Phipson B, Wu D, Hu Y, Law CW, Shi W, Smyth GK. limma powers differential expression analyses for RNA-sequencing and microarray studies. Nucleic Acids Res. 2015;43:e47.",
  # Propensity score matching
  rosenbaum1983  = "Rosenbaum PR, Rubin DB. The central role of the propensity score in observational studies for causal effects. Biometrika. 1983;70:41-55.",
  austin2011     = "Austin PC. An introduction to propensity score methods for reducing the effects of confounding in observational studies. Multivariate Behav Res. 2011;46:399-424.",
  austin2011cal  = "Austin PC. Optimal caliper widths for propensity-score matching when estimating differences in means and differences in proportions in observational studies. Pharm Stat. 2011;10:150-161.",
  austin2009     = "Austin PC. Balance diagnostics for comparing the distribution of baseline covariates between treatment groups in propensity-score matched samples. Stat Med. 2009;28:3083-3107.",
  stuart2010     = "Stuart EA. Matching methods for causal inference: a review and a look forward. Stat Sci. 2010;25:1-21.",
  rubin2001      = "Rubin DB. Using propensity scores to help design observational studies: application to the tobacco litigation. Health Serv Outcomes Res Methodol. 2001;2:169-188.",
  rosenbaum1989  = "Rosenbaum PR. Optimal matching for observational studies. J Am Stat Assoc. 1989;84:1024-1032.",
  hansen2006     = "Hansen BB, Klopfer SO. Optimal full matching and related designs via network flows. J Comput Graph Stat. 2006;15:609-627.",
  rubin_thomas2000 = "Rubin DB, Thomas N. Combining propensity score matching with additional adjustments for prognostic covariates. J Am Stat Assoc. 2000;95:573-585.",
  kuhn1955       = "Kuhn HW. The Hungarian method for the assignment problem. Naval Res Logist Q. 1955;2:83-97.",
  abadie2022     = "Abadie A, Spiess J. Robust post-matching inference. J Am Stat Assoc. 2022;117:983-995.",
  ho2011         = "Ho DE, Imai K, King G, Stuart EA. MatchIt: nonparametric preprocessing for parametric causal inference. J Stat Softw. 2011;42(8):1-28.",
  strobe2007     = "von Elm E, Altman DG, Egger M, Pocock SJ, G\u00F8tzsche PC, Vandenbroucke JP. The Strengthening the Reporting of Observational Studies in Epidemiology (STROBE) statement: guidelines for reporting observational studies. Lancet. 2007;370:1453-1457.",
  # Experimental units, pseudoreplication and nested data
  hurlbert1984   = "Hurlbert SH. Pseudoreplication and the design of ecological field experiments. Ecol Monogr. 1984;54(2):187-211.",
  lazic2010      = "Lazic SE. The problem of pseudoreplication in neuroscientific studies: is it affecting your analysis? BMC Neurosci. 2010;11:5.",
  festing2002    = "Festing MFW, Altman DG. Guidelines for the design and statistical analysis of experiments using laboratory animals. ILAR J. 2002;43(4):244-258.",
  lazic2018      = "Lazic SE, Clarke-Williams CJ, Munaf\u00F2 MR. What exactly is 'N' in cell culture and animal experiments? PLoS Biol. 2018;16(4):e2005282.",
  aarts2014      = "Aarts E, Verhage M, Veenvliet JV, Dolan CV, van der Sluis S. A solution to dependency: using multilevel analysis to accommodate nested data. Nat Neurosci. 2014;17:491-496.",
  pinheiro_bates = "Pinheiro JC, Bates DM. Mixed-Effects Models in S and S-PLUS. New York: Springer; 2000.",
  nlme_pkg       = "Pinheiro J, Bates D, R Core Team. nlme: Linear and Nonlinear Mixed Effects Models. R package. https://CRAN.R-project.org/package=nlme",
  lang_altman2015 = "Lang TA, Altman DG. Basic statistical reporting for articles published in biomedical journals: the \"Statistical Analyses and Methods in the Published Literature\" or the SAMPL Guidelines. Int J Nurs Stud. 2015;52(1):5-9.",
  benjamini1995  = "Benjamini Y, Hochberg Y. Controlling the false discovery rate: a practical and powerful approach to multiple testing. J R Stat Soc Series B. 1995;57(1):289-300.",
  cui2003        = "Cui X, Churchill GA. Statistical tests for differential expression in cDNA microarray experiments. Genome Biol. 2003;4(4):210.",
  eisen1998      = "Eisen MB, Spellman PT, Brown PO, Botstein D. Cluster analysis and display of genome-wide expression patterns. Proc Natl Acad Sci U S A. 1998;95(25):14863-14868.",
  austin_steyerberg2015 = "Austin PC, Steyerberg EW. The number of subjects per variable required in linear regression analyses. J Clin Epidemiol. 2015;68(6):627-636.",
  fox_monette1992 = "Fox J, Monette G. Generalized collinearity diagnostics. J Am Stat Assoc. 1992;87(417):178-183.",
  cook1977       = "Cook RD. Detection of influential observation in linear regression. Technometrics. 1977;19(1):15-18.",
  fox_weisberg2019 = "Fox J, Weisberg S. An R Companion to Applied Regression. 3rd ed. Thousand Oaks, CA: Sage; 2019.",
  # Graphs
  lord2020       = "Lord SJ, Velle KB, Mullins RD, Fritz-Laylin LK. SuperPlots: communicating reproducibility and variability in cell biology. J Cell Biol. 2020;219(6):e202001064.",
  goedhart2021   = "Goedhart J. SuperPlotsOfData: a web app for the transparent display and quantitative comparison of continuous data from different conditions. Mol Biol Cell. 2021;32(6):470-474.",
  cleveland1985  = "Cleveland WS. The Elements of Graphing Data. Monterey, CA: Wadsworth; 1985.",
  dieterle2006   = "Dieterle F, Ross A, Schlotterbeck G, Senn H. Probabilistic quotient normalization as robust method to account for dilution of complex biological mixtures. Application in 1H NMR metabonomics. Anal Chem. 2006;78(13):4281-4290. doi:10.1021/ac051632c",
  janitor        = "Firke S. janitor: Simple Tools for Examining and Cleaning Dirty Data. R package version 2.2.1. 2024. https://CRAN.R-project.org/package=janitor",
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
  multi_linreg = c("altman_psmr", "austin_steyerberg2015", "fox_monette1992", "cook1977", "fox_weisberg2019"),
  logistic = c("hosmer", "peduzzi1996", "vittinghoff2007", "fox_monette1992", "proc"),
  volcano = c("benjamini1995", "cui2003", "welch", "mann_whitney"),
  mixed_model = c("aarts2014", "pinheiro_bates", "nlme_pkg", "lazic2010", "hurlbert1984"),
  boot_diff = c("efron1979", "efron1987", "efron_tib", "davison", "hesterberg", "phipson", "ho2019", "boot_pkg"),
  boot_cor = c("efron1979", "efron1987", "efron_tib", "davison", "phipson", "boot_pkg")
)

#' References for the specialised modules (qPCR, batch correction).
MODULE_REFS <- list(
  "qPCR relative quantification (MIQE 2.0)" = c("bustin2025", "bustin2009", "hellemans2007", "vandesompele2002", "ruijter2021", "ruiz2021", "pfaffl2001", "livak2001", "dunnett1955", "lefever2009", "untergasser2023"),
  "qPCR standard curves, LOD and LOQ" = c("bustin2025", "forootan2017", "taylor2019", "draper_smith"),
  "Batch correction" = c("johnson2007", "leek2010", "nygaard2016", "ritchie2015", "yu2023", "dieterle2006"),
  "Propensity score matching" = c("rosenbaum1983", "austin2011", "austin2011cal", "austin2009", "stuart2010", "rubin2001", "abadie2022", "ho2011", "rosenbaum1989", "hansen2006", "rubin_thomas2000", "kuhn1955", "strobe2007")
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
  "Estimation plot" = c("ho2019"),
  "Experimental unit" = c("festing2002", "lazic2018"),
  "Pseudoreplication" = c("hurlbert1984", "lazic2010", "lazic2018"),
  "SuperPlot" = c("lord2020", "goedhart2021"),
  "Axis break" = c("cleveland1985"),
  "False discovery rate" = c("benjamini1995"),
  "Heatmap" = c("eisen1998")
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
    "p values: exact to 2\u20133 decimals; below 0.001 written as < .001 (APA) / <0.001 (NEJM); never 'p = 0.000'",
    "qPCR: efficiency from a dilution series of \u2265 4\u20135 orders of magnitude with \u2265 3 replicate wells per level; report it with a 95% CI",
    "qPCR: flag efficiencies outside 90\u2013110% (slope steeper than \u22123.32 = above 100%) and standard curves with R\u00B2 < 0.98",
    "qPCR LOD = lowest standard detected in \u2265 95% of replicates; LLOQ = lowest standard with CV of back-calculated quantity \u2264 35%",
    "qPCR: a sample counts as positive only if its Cq is \u2265 5 cycles earlier than the negative control",
    "qPCR reference genes: geNorm M < 0.5 and CV < 0.25 (similar samples), M < 1 and CV < 0.5 (heterogeneous samples)",
    "qPCR: flag technical replicates more than 0.5 cycles apart (SD of Cq)",
    "Nested data: analyse one value per experimental unit (unit means) by default; fewer than 3 units in a group gives descriptive output only",
    "Propensity score matching: caliper 0.2 SD of the logit of the propensity score",
    "Propensity score matching: covariate balance when |SMD| < 0.1; variance ratio 0.5\u20132; |SMD| > 0.25 = poor balance",
    "Batch correction: ComBat needs \u2265 2 samples per batch to adjust variances; it borrows strength across variables, so with < 10 variables a linear model is as good"),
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
    "APA 7th ed. (2020); NEJM guidelines (Harrington et al. 2019; as summarised by GraphPad FAQ 1885)",
    "MIQE 2.0 (Bustin et al. 2025)",
    "Common practice (Taylor et al. 2019); the slope\u2013efficiency relation is from MIQE 2.0. R\u00B2 cut-off: Plotwise convention",
    "Forootan et al. 2017; MIQE 2.0 notes the LOD cannot be below 3 copies",
    "MIQE 2.0 (Bustin et al. 2025)",
    "Hellemans et al. 2007 (qbase); Vandesompele et al. 2002",
    "Plotwise convention (adjustable on the qPCR page)",
    "Lazic 2010; Lazic et al. 2018 (unit means); the 3-unit minimum is a Plotwise convention",
    "Austin 2011 (Pharm Stat)",
    "Austin 2009; Rubin 2001; Stuart 2010",
    "Johnson et al. 2007; the 10-variable guide is a Plotwise convention"),
  stringsAsFactors = FALSE
)

cite <- function(keys) unname(unlist(REFS[keys[keys %in% names(REFS)]]))

#' Plain-text reference list for a result (used on screen and in Excel export)
result_refs <- function(res) {
  keys <- TEST_REFS[[res$test]] %||% character()
  if (!is.null(res$unit_info)) keys <- c(keys, "lazic2010", "lazic2018")
  if (!is.null(res$override)) keys <- c(keys, "hurlbert1984", "lazic2010")
  cite(unique(c(keys, "r_core")))
}
