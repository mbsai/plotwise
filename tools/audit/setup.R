options(warn = -1)
suppressMessages(for (f in list.files("R", full.names = TRUE)) source(f))
pg <- example_table("plantgrowth"); pg2 <- pg; pg2$data <- pg2$data[1:2]
sl <- example_table("sleep"); cg <- example_table("chick_growth"); tr <- example_table("trees")
bw <- example_table("birthwt"); tg <- example_table("toothgrowth"); am <- example_table("aml")
ir <- example_table("iris"); pu <- example_table("puromycin"); ox <- example_table("oxide")
cm <- example_table("chick_mixed"); es <- example_table("esoph_trend"); lc <- example_table("lung_cox")
qc <- example_table("quine_count"); ho <- example_table("housing_ord"); br <- example_table("birthwt_reg")
pima <- example_table("pima")
CASES <- list(
 describe=list(pg,"describe",list()), one_sample_t=list(pg,"one_sample_t",list(mu=5)), one_sample_wilcox=list(pg,"one_sample_wilcox",list(mu=5)),
 welch_t=list(pg2,"welch_t",list()), student_t=list(pg2,"student_t",list()), mann_whitney=list(pg2,"mann_whitney",list()),
 paired_t=list(sl,"paired_t",list()), wilcoxon_paired=list(sl,"wilcoxon_paired",list()), anova=list(pg,"anova",list()),
 anova_dunnett=list(pg,"anova_dunnett",list(control_group="Control")), welch_anova=list(pg,"welch_anova",list()), kruskal=list(pg,"kruskal",list()),
 rm_anova=list(cg,"rm_anova",list()), friedman=list(cg,"friedman",list()), bland_altman=list(sl,"bland_altman",list()),
 icc=list(sl,"icc",list(icc_model="twoway_agree",icc_unit="single")), pearson=list(tr,"pearson",list()), spearman=list(tr,"spearman",list()),
 kendall=list(tr,"kendall",list()), linreg=list(tr,"linreg",list()), chisq=list(bw,"chisq",list()), fisher=list(bw,"fisher",list()),
 mcnemar=list(bw,"mcnemar",list()), goodness_of_fit=list(bw,"goodness_of_fit",list(gof_expected="1, 3")), cochran_armitage=list(es,"cochran_armitage",list()),
 diag_2x2=list(bw,"diag_2x2",list()), cohens_kappa=list(bw,"cohens_kappa",list()), roc=list(pima,"roc",list()),
 boot_diff=list(pg2,"boot_diff",list(boot_R=2000,seed=11,boot_stat="mean")), boot_cor=list(tr,"boot_cor",list(boot_R=2000,seed=3)),
 dose_response=list(pu,"dose_response",list(x_scale="conc",fix_bottom=0,fix_top=NA)), twoway_anova=list(tg,"twoway_anova",list()), twoway_log=list(tg,"twoway_log",list()),
 twoway_rm=list(cm,"twoway_rm",list()), km_logrank=list(am,"km_logrank",list()), km_gehan=list(am,"km_gehan",list()), reverse_km=list(am,"reverse_km",list()),
 rmst=list(am,"rmst",list()), pca=list(ir,"pca",list()), mixed_model=list(ox,"mixed_model",list()), volcano=NULL,
 cronbach_alpha=list(ir,"cronbach_alpha",list()), multi_linreg=NULL, logistic=NULL, multi_cox=list(lc,"multi_cox",list()),
 poisson_reg=list(qc,"poisson_reg",list()), negbin_reg=list(qc,"negbin_reg",list()), ordinal_reg=list(ho,"ordinal_reg",list()), roc_compare=NULL)
br2 <- br; br2$roles$outcome <- "Low birth weight"; CASES$roc_compare <- list(br2,"roc_compare",list())
run <- function(k) { c <- CASES[[k]]; run_analysis(c[[1]], c[[2]], utils::modifyList(list(alpha=0.05), c[[3]])) }
