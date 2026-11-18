# Example datasets ----------------------------------------------------------------------
# Real, published data that ship with every R installation (packages datasets, MASS and
# survival), so students practise on genuine experiments and can cite the source.
# Each example: type, label, field, what (one line), source (citation from the dataset's
# R help page), build() -> table, goal / graph to preset, and the analyses it suits
# (used by the decision map). The first example of each table type is the default.

ex_tbl <- function(type, data, paired = FALSE, replicates = FALSE)
  list(type = type, paired = paired, replicates = replicates, data = data)

#' Long (group, value) -> one column per group, padded with NA
wide_by <- function(value, group, levels = unique(as.character(group))) {
  sp <- split(value, factor(as.character(group), levels = levels))
  n <- max(lengths(sp))
  as.data.frame(lapply(sp, function(x) c(x, rep(NA, n - length(x)))), check.names = FALSE)
}

EXAMPLES <- list(
  # ---- Nested -------------------------------------------------------------------------
  oxide = list(type = "nested", label = "Oxide layer thickness: 9 readings per production lot, two sources", field = "Chemistry / materials",
    what = "Oxide thickness on silicon wafers: 4 lots from each of two sources, 3 wafers per lot and 3 sites per wafer (9 readings per lot). The lot is the experimental unit; readings within a lot are sub-samples.",
    source = "Littell RC, Milliken GA, Stroup WW, Wolfinger RD (1996) SAS System for Mixed Models. SAS Institute, p. 155; Pinheiro JC, Bates DM (2000) Mixed-Effects Models in S and S-PLUS. Springer, Appendix A.20. R dataset: nlme::Oxide.",
    build = function() { d <- nlme::Oxide
      tb <- list(type = "nested", paired = FALSE,
                 data = stats::setNames(data.frame(paste("Source", d$Source), paste("Lot", d$Lot), d$Thickness), c("Source", "Lot", "Thickness (\u00C5)")))
      tb$design <- list(value = "subsample", unit_name = "lot", sub_name = "reading", declared = TRUE); tb },
    goal = "compare", for_tests = c("mixed_model")),
  # ---- Column -------------------------------------------------------------------------
  plantgrowth = list(type = "column", label = "Plant growth: control vs two treatments", field = "Biology",
    what = "Dried weight (g) of plants grown under a control and two different treatment conditions; 10 plants per group.",
    source = "Dobson AJ (1983) An Introduction to Statistical Modelling. Chapman and Hall. R dataset: PlantGrowth.",
    build = function() { d <- datasets::PlantGrowth
      ex_tbl("column", wide_by(d$weight, c(ctrl = "Control", trt1 = "Treatment 1", trt2 = "Treatment 2")[as.character(d$group)],
                               c("Control", "Treatment 1", "Treatment 2"))) },
    goal = "compare", for_tests = c("anova", "welch_anova", "describe", "one_sample_t", "boot_diff", "welch_t", "student_t")),
  sleep = list(type = "column", label = "Sleep drugs: the same 10 patients on two drugs (paired)", field = "Health",
    what = "Extra hours of sleep compared with control, for 10 patients who each took both drugs, so the data are paired.",
    source = "Cushny AR, Peebles AR (1905) The action of optical isomers: II hyoscines. J Physiol 32:501-510; Student (1908) Biometrika 6:20. R dataset: sleep.",
    build = function() { d <- datasets::sleep
      w <- data.frame(`Drug 1` = d$extra[d$group == 1][order(d$ID[d$group == 1])],
                      `Drug 2` = d$extra[d$group == 2][order(d$ID[d$group == 2])], check.names = FALSE)
      ex_tbl("column", w, paired = TRUE) },
    goal = "compare", for_tests = c("paired_t", "wilcoxon_paired")),
  insectsprays = list(type = "column", label = "Insect sprays: insects counted after six sprays", field = "Ecology",
    what = "Number of insects on agricultural plots treated with six insecticides (A-F); 12 plots each. Counts are skewed, which suits rank-based tests.",
    source = "Beall G (1942) The transformation of data from entomological field experiments. Biometrika 29:243-262. R dataset: InsectSprays.",
    build = function() { d <- datasets::InsectSprays; ex_tbl("column", wide_by(d$count, paste("Spray", d$spray))) },
    goal = "compare", for_tests = c("kruskal", "mann_whitney")),
  chickwts = list(type = "column", label = "Chick weights with six feed supplements", field = "Biology",
    what = "Weight (g) of chicks after six weeks on six different feed supplements; group sizes differ (10-14).",
    source = "Anonymous (1948) Biometrika 35:214. R dataset: chickwts.",
    build = function() { d <- datasets::chickwts
      lv <- levels(d$feed); ex_tbl("column", wide_by(d$weight, tools::toTitleCase(as.character(d$feed)), tools::toTitleCase(lv))) },
    goal = "compare", for_tests = c("anova")),
  chick_growth = list(type = "column", label = "Chick growth: the same chicks weighed on days 0, 10 and 21", field = "Biology",
    what = "Body weight (g) of 45 chicks measured at three ages, so the measurements are repeated on the same animals.",
    source = "Crowder M, Hand D (1990) Analysis of Repeated Measures. Chapman and Hall (example 5.3). R dataset: ChickWeight.",
    build = function() { d <- as.data.frame(datasets::ChickWeight)
      d <- d[d$Time %in% c(0, 10, 21), c("Chick", "Time", "weight")]
      w <- stats::reshape(d, idvar = "Chick", timevar = "Time", direction = "wide")
      w <- w[stats::complete.cases(w), ]
      ex_tbl("column", data.frame(`Day 0` = w$weight.0, `Day 10` = w$weight.10, `Day 21` = w$weight.21, check.names = FALSE), paired = TRUE) },
    goal = "compare", for_tests = c("rm_anova", "friedman")),
  pima = list(type = "column", label = "Diabetes test: plasma glucose in women with and without diabetes", field = "Health",
    what = "Plasma glucose (mg/dL, 2-h oral glucose tolerance test) in Pima women without (column 1) and with (column 2) diabetes, for a ROC curve.",
    source = "Smith JW, Everhart JE, Dickson WC, Knowler WC, Johannes RS (1988) Using the ADAP learning algorithm to forecast the onset of diabetes mellitus. Proc Symp Comput Appl Med Care: 261-265. R dataset: MASS::Pima.te.",
    build = function() { d <- MASS::Pima.te
      ex_tbl("column", wide_by(d$glu, c(No = "No diabetes", Yes = "Diabetes")[as.character(d$type)], c("No diabetes", "Diabetes"))) },
    goal = "roc", graph = "roc", for_tests = c("roc")),

  # ---- XY ---------------------------------------------------------------------------
  trees = list(type = "xy", label = "Black cherry trees: trunk girth vs timber volume", field = "Biology",
    what = "Girth (inches, at 4.5 ft) and usable timber volume (cubic ft) of 31 felled black cherry trees.",
    source = "Meyer HA (1953) Forest Mensuration. Penns Valley Publishers; Ryan TA, Joiner BL, Ryan BF (1976) The Minitab Student Handbook. Duxbury Press. R dataset: trees.",
    build = function() { d <- datasets::trees
      ex_tbl("xy", data.frame(`Girth (in)` = d$Girth, `Volume (cubic ft)` = d$Volume, check.names = FALSE)) },
    goal = "regression", for_tests = c("linreg", "pearson", "spearman", "boot_cor")),
  puromycin = list(type = "xy", label = "Enzyme kinetics: reaction rate vs substrate, with and without puromycin", field = "Chemistry",
    what = "Initial velocity (counts/min/min) of an enzymatic reaction at six substrate concentrations (ppm), in cells treated or not treated with puromycin. With Bottom fixed at 0 (no reaction without substrate), the EC50 approximates the Michaelis constant (Km).",
    source = "Treloar MA (1974) Effects of Puromycin on Galactosyltransferase in Golgi Membranes. MSc thesis, University of Toronto; Bates DM, Watts DG (1988) Nonlinear Regression Analysis and Its Applications. Wiley. R dataset: Puromycin.",
    build = function() { d <- datasets::Puromycin
      tr <- d[d$state == "treated", ]; un <- d$rate[d$state == "untreated"]
      ex_tbl("xy", data.frame(`Substrate (ppm)` = tr$conc, Treated = tr$rate, Untreated = c(un, rep(NA, nrow(tr) - length(un))), check.names = FALSE)) },
    goal = "dose_response", graph = "dose_curve", for_tests = c("dose_response"),
    preset = list(dr_scale = "conc", dr_fix_bottom = 0)),

  # ---- Grouped ------------------------------------------------------------------------
  toothgrowth = list(type = "grouped", label = "Guinea pig tooth growth: vitamin C source × dose", field = "Biology",
    what = "Length of odontoblasts (tooth-forming cells) in 60 guinea pigs given vitamin C as orange juice or ascorbic acid at three doses; 10 animals per combination.",
    source = "Crampton EW (1947) The growth of the odontoblast of the incisor teeth as a criterion of vitamin C intake of the guinea pig. J Nutr 33:491-504; Bliss CI (1952) The Statistics of Bioassay. Academic Press. R dataset: ToothGrowth.",
    build = function() { d <- datasets::ToothGrowth
      ex_tbl("grouped", data.frame(Supplement = c(OJ = "Orange juice", VC = "Ascorbic acid")[as.character(d$supp)],
                                   `Dose (mg/day)` = format(d$dose), `Length (µm)` = d$len, check.names = FALSE)) },
    goal = "twoway", for_tests = c("twoway_anova", "twoway_log")),
  warpbreaks = list(type = "grouped", label = "Yarn breaks: wool type × loom tension", field = "Materials",
    what = "Number of warp breaks per loom for two types of wool woven at low, medium and high tension; 9 looms per combination.",
    source = "Tippett LHC (1950) Technological Applications of Statistics. Wiley, p. 106. R dataset: warpbreaks.",
    build = function() { d <- datasets::warpbreaks
      ex_tbl("grouped", data.frame(Wool = paste("Wool", d$wool), Tension = c(L = "Low", M = "Medium", H = "High")[as.character(d$tension)],
                                   Breaks = d$breaks, check.names = FALSE)) },
    goal = "twoway", for_tests = character()),

  # ---- Contingency ------------------------------------------------------------------
  birthwt = list(type = "contingency", label = "Low birth weight and smoking during pregnancy", field = "Health",
    what = "Number of babies with low (< 2.5 kg) or normal birth weight, by whether the mother smoked during pregnancy (189 births).",
    source = "Hosmer DW, Lemeshow S (1989) Applied Logistic Regression. Wiley (Baystate Medical Center, 1986). R dataset: MASS::birthwt.",
    build = function() { d <- MASS::birthwt
      tab <- table(factor(d$smoke, 1:0, c("Smoker", "Non-smoker")), factor(d$low, 1:0, c("Low birth weight", "Normal weight")))
      ex_tbl("contingency", data.frame(Mother = rownames(tab), `Low birth weight` = as.vector(tab[, 1]),
                                       `Normal weight` = as.vector(tab[, 2]), check.names = FALSE)) },
    goal = "association", for_tests = c("fisher", "chisq")),

  # ---- Survival -----------------------------------------------------------------------
  lung = list(type = "survival", label = "Advanced lung cancer: survival by sex", field = "Health",
    what = "Days from enrolment to death or last follow-up for 228 patients with advanced lung cancer (NCCTG); Event 1 = died, 0 = still alive at last contact.",
    source = "Loprinzi CL et al. (1994) Prospective evaluation of prognostic variables from patient-completed questionnaires. J Clin Oncol 12:601-607. R dataset: survival::lung.",
    build = function() { d <- survival::lung
      ex_tbl("survival", data.frame(Days = d$time, Event = d$status - 1L, Sex = c("Male", "Female")[d$sex])) },
    goal = "km", for_tests = c("km_logrank", "km_gehan", "reverse_km")),
  aml = list(type = "survival", label = "Leukaemia remission: maintenance chemotherapy vs none", field = "Health",
    what = "Weeks until relapse for 23 patients with acute myelogenous leukaemia, with or without maintenance chemotherapy; Event 0 = still in remission at last contact.",
    source = "Miller RG (1997) Survival Analysis. Wiley. R dataset: survival::aml.",
    build = function() { d <- survival::aml
      ex_tbl("survival", data.frame(Weeks = d$time, Event = d$status, Group = as.character(d$x))) },
    goal = "km", for_tests = character()),

  # ---- Multivariable --------------------------------------------------------------------
  iris = list(type = "multivariable", label = "Iris flowers: four measurements of three species", field = "Biology",
    what = "Sepal and petal length and width (cm) of 150 flowers, 50 from each of three iris species.",
    source = "Anderson E (1935) The irises of the Gaspe Peninsula. Bull Am Iris Soc 59:2-5; Fisher RA (1936) The use of multiple measurements in taxonomic problems. Ann Eugen 7:179-188. R dataset: iris.",
    build = function() { d <- datasets::iris
      ex_tbl("multivariable", data.frame(Species = paste("I.", as.character(d$Species)), `Sepal length` = d$Sepal.Length,
        `Sepal width` = d$Sepal.Width, `Petal length` = d$Petal.Length, `Petal width` = d$Petal.Width, check.names = FALSE)) },
    goal = "pca", for_tests = c("pca")),
  metabolites = list(type = "multivariable", label = "Metabolite panel: 40 metabolites, control vs treated (simulated)", field = "Biochemistry",
    what = "Concentrations (\u00B5M) of 40 metabolites in 8 control and 8 treated samples; 8 metabolites truly change (4 up, 4 down). Simulated teaching data for volcano plots and heatmaps.",
    source = "Simulated by Plotwise with log-normal noise. Not real measurements: use it to learn the workflow.",
    build = function() ex_tbl("multivariable", omics_example()),
    goal = "volcano", graph = "volcano", for_tests = c("volcano")),
  birthwt_reg = list(type = "dataset", label = "Birth weight: mother's age, weight, race, smoking and hypertension", field = "Health",
    what = "189 births. Outcome: birth weight in grams (linear regression) or low birth weight yes/no (logistic regression); predictors of mixed types, including race as a category.",
    source = "Hosmer DW, Lemeshow S (1989) Applied Logistic Regression. Wiley. Data from Baystate Medical Center, Springfield, MA (1986). R dataset: MASS::birthwt.",
    build = function() { b <- MASS::birthwt
      d <- data.frame(`Birth weight (g)` = b$bwt, `Low birth weight` = ifelse(b$low == 1, "Yes", "No"), `Age (years)` = b$age, `Weight (lb)` = b$lwt,
                      Race = c("White", "Black", "Other")[b$race], Smoker = ifelse(b$smoke == 1, "Yes", "No"), Hypertension = ifelse(b$ht == 1, "Yes", "No"),
                      check.names = FALSE)
      list(type = "dataset", paired = FALSE, data = d,
           roles = list(outcome = "Birth weight (g)", predictors = c("Age (years)", "Weight (lb)", "Race", "Smoker", "Hypertension")),
           types = list(`Birth weight (g)` = "number", `Low birth weight` = "binary", `Age (years)` = "number", `Weight (lb)` = "number",
                        Race = "category", Smoker = "binary", Hypertension = "binary"),
           reference = list(Race = "White", Smoker = "No", Hypertension = "No", `Low birth weight` = "Yes")) },
    goal = "regression_multi", graph = "forest", for_tests = c("multi_linreg", "logistic")),
  crabs = list(type = "multivariable", label = "Rock crabs: body measurements of two species and both sexes", field = "Biology",
    what = "Five body measurements (mm) of 200 Leptograpsus crabs: blue and orange forms, males and females (50 each).",
    source = "Campbell NA, Mahon RJ (1974) A multivariate study of variation in two species of rock crab of genus Leptograpsus. Aust J Zool 22:417-425. R dataset: MASS::crabs.",
    build = function() { d <- MASS::crabs
      grp <- paste(c(B = "Blue", O = "Orange")[as.character(d$sp)], c(M = "male", F = "female")[as.character(d$sex)])
      ex_tbl("multivariable", data.frame(Group = grp, `Frontal lobe` = d$FL, `Rear width` = d$RW, `Carapace length` = d$CL,
                                         `Carapace width` = d$CW, `Body depth` = d$BD, check.names = FALSE)) },
    goal = "pca", for_tests = character())
)

examples_for_type <- function(type) names(EXAMPLES)[vapply(EXAMPLES, function(e) e$type == type, TRUE)]

#' Build an example table, remembering where it came from
example_table <- function(id) {
  e <- EXAMPLES[[id]]; tb <- e$build(); tb$example <- id
  if (is.null(tb$design) && !is.null(EXAMPLE_UNITS[[id]]))
    tb$design <- list(value = "unit", unit_name = EXAMPLE_UNITS[[id]], sub_name = "measurement", declared = TRUE)
  tb
}

#' What one value is in each example (from the dataset's documentation): every value comes
#' from a different, independently treated unit, so the design is declared for the user.
EXAMPLE_UNITS <- list(plantgrowth = "plant", sleep = "patient", insectsprays = "plot", chickwts = "chick", chick_growth = "chick",
                      pima = "woman", trees = "tree", puromycin = "reaction", toothgrowth = "guinea pig", warpbreaks = "loom",
                      birthwt = "mother", lung = "patient", aml = "patient", iris = "flower", crabs = "crab", metabolites = "sample", birthwt_reg = "mother")

#' Best example for an analysis (decision map); falls back to the first of the table type
example_for_test <- function(test, type) {
  hit <- names(EXAMPLES)[vapply(EXAMPLES, function(e) test %in% e$for_tests && e$type == type, TRUE)]
  if (length(hit)) hit[1] else examples_for_type(type)[1]
}
