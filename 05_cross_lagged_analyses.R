# 05_cross_lagged_analyses.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Longitudinal associations between herpes zoster and persistent headache: at-risk cross-lagged regressions (primary analysis), pooled models, sensitivity analyses, and the CLPM and RI-CLPM fitted for comparison.
# Input: output/data/03_HRS_analysis_dataset.RData
# Output (output/results): Figure 2, Supplementary Tables S8-S15, Check_cross_lagged_analyses.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
library(lavaan)
library(survey)
library(forestploter)
library(grid)
library(openxlsx)
library(flextable)
library(officer)
# Input folder with the analysis dataset created by 03_analysis_dataset.R (paths are relative to the repository root)
input_dir <- base::file.path("output", "data")
# Output folder for tables, figures, and check files
output_dir <- base::file.path("output", "results")
if(!base::dir.exists(output_dir)) base::dir.create(output_dir, recursive = TRUE)
# Analysis dataset
base::load(base::file.path(input_dir, "03_HRS_analysis_dataset.RData"))
## Helper functions ----
# P value format (<0.001, otherwise three decimals)
fmt_p <- function(p) base::ifelse(base::is.na(p), "", base::ifelse(p < 0.001, "<0.001", base::sprintf("%.3f", p)))
# Thousands separator
fmt_n <- function(x) base::format(x, big.mark = ",", trim = TRUE)
# Estimate with 95% CI
fmt_ci <- function(e, l, u, d = 3) base::sprintf(base::paste0("%.", d, "f (%.", d, "f, %.", d, "f)"), e, l, u)
# Three-line table style
three_line <- function(df) {
  bd_thick <- officer::fp_border(color = "black", width = 1.5)
  bd_thin <- officer::fp_border(color = "black", width = 0.75)
  ft <- flextable::flextable(df)
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft, part = "header", border = bd_thick)
  ft <- flextable::hline_bottom(ft, part = "header", border = bd_thin)
  ft <- flextable::hline_bottom(ft, part = "body", border = bd_thick)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = 8, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}
# Save tables to docx (tabs is a list; non-empty names are printed as subheadings; landscape = TRUE for a landscape page)
save_docx <- function(tabs, title, path, landscape = FALSE) {
  doc <- officer::read_docx()
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(title, officer::fp_text(font.family = "Times New Roman", font.size = 10, bold = TRUE))))
  for(i in base::seq_along(tabs)) {
    nm <- if(base::is.null(base::names(tabs))) "" else base::names(tabs)[i]
    if(nm != "") doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(nm, officer::fp_text(font.family = "Times New Roman", font.size = 9, italic = TRUE))))
    doc <- flextable::body_add_flextable(doc, three_line(tabs[[i]]))
  }
  if(landscape) doc <- officer::body_end_section_landscape(doc)
  base::print(doc, target = path)
  base::cat("Saved:", path, "\n")
}
## Analysis data (new-onset herpes zoster defined only among participants at risk at the start of each interval) ----
# Nodes: X1 cumulative herpes zoster history in 2008; X2 new onset in 2008-2012 (defined only for participants without a history in 2008); X3 new onset in 2012-2016 (defined only for participants without a history by 2012); Y1-Y3 persistent headache in 2008, 2012, and 2016; X2_Old and X3_Old keep the coding of the comparison panel models (prior history coded 0)
d <- HRS_Analysis %>% dplyr::mutate(X1 = Shingles_9, X2_Old = HZ_New_9_11, X3_Old = HZ_New_11_13, X2 = base::ifelse(Shingles_9 == 1, NA_real_, HZ_New_9_11), X3 = base::ifelse(HZ_Cum_11 %in% 0, HZ_New_11_13, NA_real_), Y1 = Headache_9, Y2 = Headache_11, Y3 = Headache_13, Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
# Baseline covariates (age and BMI rescaled for numerical stability)
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
cov_lab <- c(Age_10 = "Age (per 10 years)", Female = "Female", Race_Black = "Non-Hispanic Black (vs non-Hispanic White)", Race_Hispanic = "Hispanic (vs non-Hispanic White)", Race_Other = "Other race (vs non-Hispanic White)", Edu_Medium = "Upper secondary or vocational (vs less than upper secondary)", Edu_High = "Tertiary (vs less than upper secondary)", BMI_5 = "Body mass index (per 5 kg/m²)", Smoking_Current = "Current smoking", Drinking = "Current drinking", Diabetes_Mellitus = "Diabetes", Hypertension = "Hypertension", Heart_Disease = "Heart disease", Cancer = "Cancer", Chronic_Lung_Disease = "Chronic lung disease", CESD_8 = "Depressive symptoms (CESD-8, per point)")
term_lab <- c(cov_lab, X1 = "HZ history (2008)", X2 = "New-onset HZ (2008–2012)", Y1 = "Persistent headache (2008)", Y2 = "Persistent headache (2012)")
cv <- base::paste(covs, collapse = " + ")
base::cat("Participants:", base::nrow(d), "| X2 defined:", base::sum(!base::is.na(d$X2)), "| X3 defined:", base::sum(!base::is.na(d$X3)), "| Y2 observed:", base::sum(!base::is.na(d$Y2)), "| Y3 observed:", base::sum(!base::is.na(d$Y3)), "\n")
## Coding of new-onset herpes zoster (the comparison panel models count participants not at risk as non-events) ----
# By interval: participants not at risk, participants not at risk coded 0 in the comparison models, participants with unknown status, and participants at risk with new-onset events
audit <- base::data.frame(Interval = c("2008–2012", "2012–2016"), `Prior HZ history at start of interval (not at risk), n` = c(base::sum(d$Shingles_9 == 1), base::sum(d$HZ_Cum_11 %in% 1)), `Coded 0 in the previous version although not at risk, n` = c(base::sum(d$Shingles_9 == 1 & d$X2_Old %in% 0), base::sum(d$HZ_Cum_11 %in% 1 & d$X3_Old %in% 0)), `HZ status at start of interval unknown, n` = c(0L, base::sum(base::is.na(d$HZ_Cum_11))), `Previously coded although status at start unknown, n` = c(0L, base::sum(base::is.na(d$HZ_Cum_11) & !base::is.na(d$X3_Old))), `At risk with observed incident status, n` = c(base::sum(!base::is.na(d$X2)), base::sum(!base::is.na(d$X3))), `New-onset HZ, n` = c(base::sum(d$X2 %in% 1), base::sum(d$X3 %in% 1)), check.names = FALSE)
base::print(audit, row.names = FALSE)
## Convergence and admissibility of the comparison panel models (CLPM and RI-CLPM; reported for comparison and not used for inference) ----
# Cross-lagged panel model (CLPM)
clpm_model <- base::paste(c(base::paste("Y1 ~", cv), base::paste("X1 ~", cv), base::paste("Y2 ~ a1*Y1 + b2*X1 +", cv), base::paste("X2 ~ s1*X1 + b1*Y1 +", cv), base::paste("Y3 ~ a2*Y2 + b4*X2 + c1*X1 +", cv), base::paste("X3 ~ s2*X2 + s3*X1 + b3*Y2 +", cv), "X1 ~~ r1*Y1", "X2 ~~ r2*Y2", "X3 ~~ r3*Y3"), collapse = "\n")
# Random-intercept cross-lagged panel model (RI-CLPM)
riclpm_model <- base::paste(c("RIx =~ 1*X1 + 1*X2 + 1*X3", "RIy =~ 1*Y1 + 1*Y2 + 1*Y3", "wx1 =~ 1*X1", "wx2 =~ 1*X2", "wx3 =~ 1*X3", "wy1 =~ 1*Y1", "wy2 =~ 1*Y2", "wy3 =~ 1*Y3", "X1 ~~ 0*X1", "X2 ~~ 0*X2", "X3 ~~ 0*X3", "Y1 ~~ 0*Y1", "Y2 ~~ 0*Y2", "Y3 ~~ 0*Y3", "wx2 ~ s1*wx1 + b1*wy1", "wy2 ~ a1*wy1 + b2*wx1", "wx3 ~ s2*wx2 + b3*wy2", "wy3 ~ a2*wy2 + b4*wx2", "wx1 ~~ r1*wy1", "wx2 ~~ r2*wy2", "wx3 ~~ r3*wy3", "wx1 ~~ wx1", "wy1 ~~ wy1", "wx2 ~~ wx2", "wy2 ~~ wy2", "wx3 ~~ wx3", "wy3 ~~ wy3", "RIx ~~ RIx", "RIy ~~ RIy", "RIx ~~ ri*RIy", "RIx ~~ 0*wx1 + 0*wy1", "RIy ~~ 0*wx1 + 0*wy1", base::paste("X1 + X2 + X3 + Y1 + Y2 + Y3 ~", cv)), collapse = "\n")
# Fitting function (MLR with FIML; binary variables treated as continuous, i.e. linear probability specification)
fit_sem <- function(model, dat) lavaan::sem(model, data = dat, estimator = "MLR", missing = "fiml", fixed.x = TRUE)
# Data with the comparison coding (prior history coded 0 for new onset)
d_old <- d %>% dplyr::mutate(X2 = X2_Old, X3 = X3_Old)
fit_clpm_old <- fit_sem(clpm_model, d_old)
fit_ri_old <- fit_sem(riclpm_model, d_old)
# Extract labelled parameters
get_pe <- function(fit) lavaan::parameterEstimates(fit, standardized = TRUE) %>% dplyr::filter(label != "", op %in% c("~", "~~")) %>% dplyr::distinct(label, .keep_all = TRUE)
# Model fit rows
fit_row <- function(fit, name) {
  fm <- lavaan::fitMeasures(fit)
  pick <- function(nms) {
    v <- base::as.numeric(fm[base::intersect(nms, base::names(fm))])
    v <- v[!base::is.na(v)]
    if(base::length(v) > 0) v[1] else NA_real_
  }
  base::data.frame(Model = name, N = fmt_n(lavaan::lavInspect(fit, "ntotal")), `Scaled χ²` = base::sprintf("%.2f", pick(c("chisq.scaled", "chisq"))), df = pick(c("df.scaled", "df")), P = fmt_p(pick(c("pvalue.scaled", "pvalue"))), CFI = base::sprintf("%.3f", pick(c("cfi.robust", "cfi.scaled", "cfi"))), TLI = base::sprintf("%.3f", pick(c("tli.robust", "tli.scaled", "tli"))), `RMSEA (90% CI)` = fmt_ci(pick(c("rmsea.robust", "rmsea.scaled", "rmsea")), pick(c("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower")), pick(c("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper"))), SRMR = base::sprintf("%.3f", pick("srmr")), check.names = FALSE)
}
# Admissibility checks (convergence, lavaan solution checks, negative variance estimates)
adm_row <- function(fit, name) {
  nv <- lavaan::parameterEstimates(fit) %>% dplyr::filter(op == "~~", lhs == rhs, est < 0)
  ok <- base::suppressWarnings(lavaan::lavInspect(fit, "post.check"))
  dplyr::bind_cols(fit_row(fit, name), base::data.frame(Converged = base::ifelse(lavaan::lavInspect(fit, "converged"), "Yes", "No"), `Admissible solution` = base::ifelse(base::isTRUE(ok), "Yes", "No"), `Negative variance estimates` = if(base::nrow(nv) > 0) base::paste(base::sprintf("%s = %.4f", nv$lhs, nv$est), collapse = "; ") else "None", check.names = FALSE))
}
tab_s10 <- dplyr::bind_rows(adm_row(fit_clpm_old, "CLPM (previous version)"), adm_row(fit_ri_old, "RI-CLPM (previous version)"))
base::print(tab_s10, row.names = FALSE)
# RI-CLPM random-intercept and within-person variances (negative variances flagged)
ri_comp <- c(RIx = "Random intercept, herpes zoster", RIy = "Random intercept, persistent headache", wx1 = "Within-person HZ, 2008", wx2 = "Within-person HZ, 2008–2012 (residual)", wx3 = "Within-person HZ, 2012–2016 (residual)", wy1 = "Within-person headache, 2008", wy2 = "Within-person headache, 2012 (residual)", wy3 = "Within-person headache, 2016 (residual)")
tab_s11 <- lavaan::parameterEstimates(fit_ri_old) %>% dplyr::filter(op == "~~", lhs == rhs, lhs %in% base::names(ri_comp)) %>% dplyr::transmute(Component = base::unname(ri_comp[lhs]), Variance = base::sprintf("%.4f", est), SE = base::sprintf("%.4f", se), `P value` = fmt_p(pvalue), `Negative estimate` = base::ifelse(est < 0, "Yes", "No"))
base::print(tab_s11, row.names = FALSE)
## At-risk cross-lagged regressions (primary analysis: logistic regression ORs; linear probability model RDs on the scale of the comparison models) ----
# The four cross-lagged equations (risk: All = full cohort, X1 = no history in 2008, Cum11 = no history by 2012; adj = prior headache measurements adjusted for, separated by semicolons)
eq_spec <- base::data.frame(Eq = c("F1", "R1", "F2", "R2"), Direction = c("Herpes zoster → persistent headache", "Persistent headache → new-onset herpes zoster", "Herpes zoster → persistent headache", "Persistent headache → new-onset herpes zoster"), Interval = c("2008–2012", "2008–2012", "2012–2016", "2012–2016"), Path = c("HZ history (2008) → persistent headache (2012)", "Persistent headache (2008) → new-onset HZ (2008–2012)", "New-onset HZ (2008–2012) → persistent headache (2016)", "Persistent headache (2012) → new-onset HZ (2012–2016)"), Sample = c("Full cohort", "At risk: no HZ history in 2008", "No HZ history in 2008 (incident episodes only)", "At risk: no HZ history by 2012"), y = c("Y2", "X2", "Y3", "X3"), x = c("X1", "Y1", "X2", "Y2"), adj = c("Y1", "", "Y2;Y1", ""), risk = c("All", "X1", "X1", "Cum11"), status = c("Status_11", "Status_11", "Status_13", "Status_13"), proxy = c("Proxy_11", "Proxy_11", "Proxy_13", "Proxy_13"), stringsAsFactors = FALSE)
# Equation helpers (adjustment variables, formula, population at risk, and complete-case data)
adj_of <- function(i) if(eq_spec$adj[i] == "") base::character(0) else base::strsplit(eq_spec$adj[i], ";")[[1]]
eq_formula <- function(i) stats::as.formula(base::paste(eq_spec$y[i], "~", base::paste(c(eq_spec$x[i], adj_of(i), covs), collapse = " + ")))
risk_set <- function(dat, r) if(r == "X1") dat %>% dplyr::filter(X1 == 0) else if(r == "Cum11") dat %>% dplyr::filter(HZ_Cum_11 %in% 0) else dat
dd_eq <- function(i, dat, wvar = NULL) {
  v <- c(eq_spec$y[i], eq_spec$x[i], adj_of(i), covs, wvar)
  dd <- risk_set(dat, eq_spec$risk[i])
  dd[stats::complete.cases(dd[, v]), , drop = FALSE]
}
# Estimate one equation (unweighted ORs from logistic regression with model-based standard errors; weighted ORs from svyglm; RDs from linear probability models with robust standard errors)
fit_eq <- function(dd, f, term, wvar = NULL) {
  dd$.w <- if(base::is.null(wvar)) 1 else dd[[wvar]]
  des <- survey::svydesign(ids = ~1, weights = ~.w, data = dd)
  m_or <- if(base::is.null(wvar)) stats::glm(f, data = dd, family = stats::binomial()) else survey::svyglm(f, design = des, family = stats::quasibinomial())
  m_rd <- survey::svyglm(f, design = des, family = stats::gaussian())
  b <- stats::coef(m_or)[[term]]
  se <- base::sqrt(stats::vcov(m_or)[term, term])
  rd <- stats::coef(m_rd)[[term]]
  rdse <- base::sqrt(stats::vcov(m_rd)[term, term])
  yv <- dd[[base::all.vars(f)[1]]]
  base::data.frame(N = base::nrow(dd), Events = base::sum(yv == 1), OR = base::exp(b), OR_L = base::exp(b - 1.96 * se), OR_U = base::exp(b + 1.96 * se), P = 2 * stats::pnorm(-base::abs(b / se)), RD = rd, RD_L = rd - 1.96 * rdse, RD_U = rd + 1.96 * rdse, RD_P = 2 * stats::pnorm(-base::abs(rd / rdse)), row.names = NULL)
}
# Run one equation (term defaults to the cross-lagged exposure)
run_eq <- function(i, dat, wvar = NULL, term = NULL) fit_eq(dd_eq(i, dat, wvar), eq_formula(i), if(base::is.null(term)) eq_spec$x[i] else term, wvar)
# Primary analysis of the four cross-lagged paths
eq_res <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(eq_spec)), function(i) base::data.frame(eq_spec[i, c("Eq", "Direction", "Interval", "Path", "Sample")], run_eq(i, d), row.names = NULL)))
base::print(eq_res %>% dplyr::mutate(dplyr::across(c(OR, OR_L, OR_U, P, RD, RD_L, RD_U, RD_P), ~ base::round(.x, 3))) %>% dplyr::select(Eq, Path, N, Events, OR, OR_L, OR_U, P, RD, RD_P), row.names = FALSE)
# Autoregressive headache paths (from equations F1 and F2)
ar_res <- dplyr::bind_rows(base::data.frame(Interval = "2008–2012", Path = "Persistent headache (2008) → persistent headache (2012)", Sample = eq_spec$Sample[1], run_eq(1, d, term = "Y1")), base::data.frame(Interval = "2012–2016", Path = "Persistent headache (2012) → persistent headache (2016)", Sample = eq_spec$Sample[3], run_eq(3, d, term = "Y2")))
# All covariate estimates of each equation (logistic regression ORs)
cov_res <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(eq_spec)), function(i) {
  m <- stats::glm(eq_formula(i), data = dd_eq(i, d), family = stats::binomial())
  co <- base::summary(m)$coefficients
  co <- co[base::rownames(co) != "(Intercept)", , drop = FALSE]
  base::data.frame(Equation = eq_spec$Path[i], Term = base::unname(term_lab[base::rownames(co)]), OR = base::exp(co[, 1]), L = base::exp(co[, 1] - 1.96 * co[, 2]), U = base::exp(co[, 1] + 1.96 * co[, 2]), P = co[, 4], row.names = NULL)
}))
## Pooled models across the two intervals and tests of heterogeneity ----
# Headache to new-onset herpes zoster: pooled discrete-time model with one row per participant and interval, restricted to participants at risk; exposure is headache at the start of the interval
rev_stack <- dplyr::bind_rows(d %>% dplyr::filter(X1 == 0) %>% dplyr::transmute(ID, Interval2 = 0, Event = X2, Expo = Y1, dplyr::across(dplyr::all_of(covs))), d %>% dplyr::filter(HZ_Cum_11 %in% 0) %>% dplyr::transmute(ID, Interval2 = 1, Event = X3, Expo = Y2, dplyr::across(dplyr::all_of(covs))))
# Herpes zoster to headache: stacked model with history in 2008 as the exposure for the first interval (full cohort) and new onset in 2008-2012 for the second (no history in 2008), adjusted for headache at the start of each interval
fwd_stack <- dplyr::bind_rows(d %>% dplyr::transmute(ID, Interval2 = 0, Event = Y2, Expo = X1, HA_Prev = Y1, dplyr::across(dplyr::all_of(covs))), d %>% dplyr::filter(X1 == 0) %>% dplyr::transmute(ID, Interval2 = 1, Event = Y3, Expo = X2, HA_Prev = Y2, dplyr::across(dplyr::all_of(covs))))
# Pooled model estimates (cluster-robust variance by participant; the Wald test of Expo:Interval2 tests heterogeneity across intervals)
pool_fit <- function(st, extra = NULL) {
  st <- st[stats::complete.cases(st), ]
  st$.w <- 1
  des <- survey::svydesign(ids = ~ID, weights = ~.w, data = st)
  rhs <- base::paste(c("Expo", "Interval2", extra, covs), collapse = " + ")
  m <- survey::svyglm(stats::as.formula(base::paste("Event ~", rhs)), design = des, family = stats::quasibinomial())
  mr <- survey::svyglm(stats::as.formula(base::paste("Event ~", rhs)), design = des, family = stats::gaussian())
  mi <- survey::svyglm(stats::as.formula(base::paste("Event ~ Expo * Interval2 +", base::paste(c(extra, covs), collapse = " + "))), design = des, family = stats::quasibinomial())
  b <- stats::coef(m)[["Expo"]]
  se <- base::sqrt(stats::vcov(m)["Expo", "Expo"])
  rd <- stats::coef(mr)[["Expo"]]
  rdse <- base::sqrt(stats::vcov(mr)["Expo", "Expo"])
  base::data.frame(Person_intervals = base::nrow(st), Persons = base::length(base::unique(st$ID)), Events = base::sum(st$Event == 1), OR = base::exp(b), OR_L = base::exp(b - 1.96 * se), OR_U = base::exp(b + 1.96 * se), P = 2 * stats::pnorm(-base::abs(b / se)), RD = rd, RD_L = rd - 1.96 * rdse, RD_U = rd + 1.96 * rdse, RD_P = 2 * stats::pnorm(-base::abs(rd / rdse)), P_het = base::as.numeric(survey::regTermTest(mi, ~Expo:Interval2)$p), row.names = NULL)
}
pool_f <- pool_fit(fwd_stack, "HA_Prev")
pool_r <- pool_fit(rev_stack)
base::print(dplyr::bind_rows(Forward = pool_f, Reverse = pool_r, .id = "Direction") %>% dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ base::round(.x, 3))), row.names = FALSE)
## Sensitivity analyses for missing outcome data and deaths (all four cross-lagged equations) ----
# Inverse probability of censoring weights (participants alive at the outcome wave; baseline predictors only)
ipcw_eq <- function(i) {
  a <- risk_set(d, eq_spec$risk[i]) %>% dplyr::filter(.data[[eq_spec$status[i]]] != "Dead")
  a$R <- base::as.integer(stats::complete.cases(a[, c(eq_spec$y[i], eq_spec$x[i], adj_of(i), covs)]))
  pr <- c("X1", "Y1", covs)
  pr <- pr[base::sapply(pr, function(z) base::length(base::unique(stats::na.omit(a[[z]]))) > 1)]
  pm <- stats::glm(stats::as.formula(base::paste("R ~", base::paste(pr, collapse = " + "))), data = a, family = stats::binomial())
  a$ipcw <- base::mean(a$R) / stats::predict(pm, newdata = a, type = "response")
  run_eq(i, a %>% dplyr::filter(R == 1), "ipcw")
}
# Bounding analyses for deaths (participants who died by the outcome wave are assigned val)
death_fill <- function(i, val) {
  dd <- d
  idx <- dd[[eq_spec$status[i]]] == "Dead" & base::is.na(dd[[eq_spec$y[i]]])
  dd[[eq_spec$y[i]]][idx] <- val
  dd
}
s15_raw <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(eq_spec)), function(i) {
  px <- eq_spec$proxy[i]
  dplyr::bind_rows(base::data.frame(Analysis = "Complete cases (main analysis)", run_eq(i, d)), base::data.frame(Analysis = "Excluding participants with imputed covariates", run_eq(i, d %>% dplyr::filter(Imputed_Any == 0))), base::data.frame(Analysis = "Self-reported outcome-wave interviews only", run_eq(i, d[!(d[[px]] %in% c(1, 2)), , drop = FALSE])), base::data.frame(Analysis = "HRS respondent weights", run_eq(i, d %>% dplyr::filter(Weight_Resp_9 > 0), "Weight_Resp_9")), base::data.frame(Analysis = "Inverse probability of censoring weights (survivors)", ipcw_eq(i)), base::data.frame(Analysis = "Hypothetical bound: deaths with missing outcome assigned 0", run_eq(i, death_fill(i, 0))), base::data.frame(Analysis = "Hypothetical bound: deaths with missing outcome assigned 1", run_eq(i, death_fill(i, 1)))) %>% dplyr::mutate(Interval = eq_spec$Interval[i], Path = eq_spec$Path[i], .before = 1)
}))
## Supplementary Tables S8 and S9: coding of new-onset herpes zoster and at-risk cross-lagged regressions ----
tab_s8 <- audit %>% dplyr::mutate(dplyr::across(-Interval, fmt_n))
tab_s9_cross <- eq_res %>% dplyr::transmute(Interval, Path, Sample, `Events/N` = base::paste0(fmt_n(Events), "/", fmt_n(N)), `OR (95% CI)` = fmt_ci(OR, OR_L, OR_U, 2), `P value` = fmt_p(P), `RD, percentage points (95% CI)` = fmt_ci(RD * 100, RD_L * 100, RD_U * 100, 2), `P value (LPM)` = fmt_p(RD_P))
tab_s9_auto <- ar_res %>% dplyr::transmute(Interval, Path, Sample, `Events/N` = base::paste0(fmt_n(Events), "/", fmt_n(N)), `OR (95% CI)` = fmt_ci(OR, OR_L, OR_U, 2), `P value` = fmt_p(P), `RD, percentage points (95% CI)` = fmt_ci(RD * 100, RD_L * 100, RD_U * 100, 2), `P value (LPM)` = fmt_p(RD_P))
save_docx(base::list(tab_s8), "Supplementary Table S8. Participants not at risk of new-onset herpes zoster by interval and their coding in the cross-lagged analyses", base::file.path(output_dir, "Table S8.docx"), landscape = TRUE)
save_docx(base::list("Cross-lagged paths" = tab_s9_cross, "Autoregressive paths of persistent headache" = tab_s9_auto), "Supplementary Table S9. Cross-lagged associations between herpes zoster and persistent headache among participants at risk", base::file.path(output_dir, "Table S9.docx"), landscape = TRUE)
## Supplementary Tables S10-S12: comparison panel models ----
prev_meta <- base::data.frame(label = c("b2", "b1", "b4", "b3"), Eq = c("F1", "R1", "F2", "R2"))
mk_prev <- function(fit, nm) {
  out <- get_pe(fit) %>% dplyr::filter(label %in% prev_meta$label) %>% dplyr::transmute(label, v1 = fmt_ci(est, ci.lower, ci.upper), v2 = fmt_p(pvalue))
  base::names(out) <- c("label", base::paste0(nm, ": b (95% CI)"), base::paste0(nm, ": P"))
  out
}
tab_s12 <- prev_meta %>% dplyr::left_join(mk_prev(fit_clpm_old, "Previous CLPM"), by = "label") %>% dplyr::left_join(mk_prev(fit_ri_old, "Previous RI-CLPM"), by = "label") %>% dplyr::left_join(eq_res %>% dplyr::transmute(Eq, Interval, Path, `Revised: OR (95% CI)` = fmt_ci(OR, OR_L, OR_U, 2), `Revised: P` = fmt_p(P), `Revised LPM: RD (95% CI)` = fmt_ci(RD, RD_L, RD_U), `Revised LPM: P` = fmt_p(RD_P)), by = "Eq") %>% dplyr::select(Interval, Path, dplyr::everything(), -label, -Eq)
save_docx(base::list(tab_s10), "Supplementary Table S10. Convergence, admissibility, and fit of the cross-lagged panel model and random-intercept cross-lagged panel model fitted for comparison", base::file.path(output_dir, "Table S10.docx"), landscape = TRUE)
save_docx(base::list(tab_s11), "Supplementary Table S11. Variance components of the random-intercept cross-lagged panel model fitted for comparison", base::file.path(output_dir, "Table S11.docx"))
save_docx(base::list(tab_s12), "Supplementary Table S12. Cross-lagged estimates from the panel models fitted for comparison and from the at-risk regressions", base::file.path(output_dir, "Table S12.docx"), landscape = TRUE)
## Supplementary Table S13: full estimates of the at-risk cross-lagged equations ----
tab_s13 <- cov_res %>% dplyr::transmute(Equation, Term, `OR (95% CI)` = fmt_ci(OR, L, U, 2), `P value` = fmt_p(P)) %>% dplyr::mutate(Equation = base::ifelse(base::duplicated(Equation), "", Equation))
save_docx(base::list(tab_s13), "Supplementary Table S13. Full estimates of the at-risk cross-lagged logistic regression equations", base::file.path(output_dir, "Table S13.docx"))
## Supplementary Table S14: pooled estimates and tests of heterogeneity ----
tab_s14 <- dplyr::bind_rows(base::data.frame(Direction = "Herpes zoster → persistent headache", Model = "Stacked logistic model (2008 HZ history; 2008–2012 new-onset HZ), adjusted for headache at start of interval", pool_f), base::data.frame(Direction = "Persistent headache → new-onset herpes zoster", Model = "Discrete-time logistic model among person-intervals at risk", pool_r)) %>% dplyr::transmute(Direction, Model, `Person-intervals (persons)` = base::paste0(fmt_n(Person_intervals), " (", fmt_n(Persons), ")"), Events = fmt_n(Events), `Pooled OR (95% CI)` = fmt_ci(OR, OR_L, OR_U, 2), `P value` = fmt_p(P), `Pooled RD, percentage points (95% CI)` = fmt_ci(RD * 100, RD_L * 100, RD_U * 100, 2), `P for heterogeneity across intervals` = fmt_p(P_het))
save_docx(base::list(tab_s14), "Supplementary Table S14. Pooled estimates across the two intervals and tests of heterogeneity in the cross-lagged analyses (cluster-robust variance by participant)", base::file.path(output_dir, "Table S14.docx"), landscape = TRUE)
## Supplementary Table S15: sensitivity analyses for missing outcome data and deaths ----
tab_s15 <- s15_raw %>% dplyr::transmute(Interval, Path, Analysis, `Events/N` = base::paste0(fmt_n(Events), "/", fmt_n(N)), `OR (95% CI)` = fmt_ci(OR, OR_L, OR_U, 2), `P value` = fmt_p(P)) %>% dplyr::mutate(Interval = base::ifelse(base::duplicated(base::paste(Interval, Path)), "", Interval), Path = base::ifelse(Interval == "", "", Path))
save_docx(base::list(tab_s15), "Supplementary Table S15. Sensitivity analyses for missing outcome data and deaths in the at-risk cross-lagged equations", base::file.path(output_dir, "Table S15.docx"), landscape = TRUE)
## Figure 2: forest plot of the at-risk cross-lagged regressions ----
tm_a <- forestploter::forest_theme(base_size = 9, base_family = "Arial", core = list(fg_params = list(hjust = 0, x = 0.01, fontface = "plain"), bg_params = list(fill = c("white", ggplot2::alpha("#F1E4D3", 0.45)))), colhead = list(fg_params = list(hjust = 0, fontface = "bold"), bg_params = list(fill = "#E6D3BC")), refline_gp = grid::gpar(col = "black", lty = "dashed", lwd = 0.8), ci_pch = 18, ci_col = "#333333", ci_fill = "#A83232", ci_lwd = 1.5, footnote_gp = grid::gpar(col = "#636363", fontface = "italic", cex = 0.8), vertline_gp = grid::gpar(col = "#d0d0d0", lty = "solid", lwd = 0.5))
blank_col <- base::paste(base::rep(" ", 24), collapse = " ")
# Row order: forward heading, F1, F2, forward pooled, reverse heading, R1, R2, reverse pooled
f2_kind <- c("header", "data", "data", "pooled", "header", "data", "data", "pooled")
f2_or <- c(NA, eq_res$OR[1], eq_res$OR[3], pool_f$OR, NA, eq_res$OR[2], eq_res$OR[4], pool_r$OR)
f2_lo <- c(NA, eq_res$OR_L[1], eq_res$OR_L[3], pool_f$OR_L, NA, eq_res$OR_L[2], eq_res$OR_L[4], pool_r$OR_L)
f2_hi <- c(NA, eq_res$OR_U[1], eq_res$OR_U[3], pool_f$OR_U, NA, eq_res$OR_U[2], eq_res$OR_U[4], pool_r$OR_U)
f2_p <- c(NA, eq_res$P[1], eq_res$P[3], pool_f$P, NA, eq_res$P[2], eq_res$P[4], pool_r$P)
fp2 <- base::data.frame(Path = c("Herpes zoster → persistent headache", "   2008 HZ history → 2012 headache", "   2008–2012 new-onset HZ → 2016 headache", "   Pooled across intervals", "Persistent headache → new-onset herpes zoster", "   2008 headache → 2008–2012 new-onset HZ", "   2012 headache → 2012–2016 new-onset HZ", "   Pooled across intervals (discrete-time)"), Sample = c("", eq_res$Sample[1], eq_res$Sample[3], "Person-intervals", "", eq_res$Sample[2], eq_res$Sample[4], "Person-intervals at risk"), `Events/N` = c("", base::paste0(fmt_n(eq_res$Events[1]), "/", fmt_n(eq_res$N[1])), base::paste0(fmt_n(eq_res$Events[3]), "/", fmt_n(eq_res$N[3])), base::paste0(fmt_n(pool_f$Events), "/", fmt_n(pool_f$Person_intervals)), "", base::paste0(fmt_n(eq_res$Events[2]), "/", fmt_n(eq_res$N[2])), base::paste0(fmt_n(eq_res$Events[4]), "/", fmt_n(eq_res$N[4])), base::paste0(fmt_n(pool_r$Events), "/", fmt_n(pool_r$Person_intervals))), ` ` = blank_col, `OR (95% CI)` = base::ifelse(base::is.na(f2_or), "", fmt_ci(f2_or, f2_lo, f2_hi, 2)), `P value` = fmt_p(f2_p), `P for heterogeneity` = c("", "", "", fmt_p(pool_f$P_het), "", "", "", fmt_p(pool_r$P_het)), check.names = FALSE)
# Axis limits and log-scale ticks
x_lo <- base::max(0.25, base::floor(base::min(f2_lo, na.rm = TRUE) * 10) / 10)
x_hi <- base::ceiling(base::max(f2_hi, na.rm = TRUE) * 2) / 2
tick_cand <- c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8)
p2 <- forestploter::forest(fp2, est = f2_or, lower = f2_lo, upper = f2_hi, ci_column = 4, ref_line = 1, x_trans = "log", xlim = c(x_lo, x_hi), ticks_at = tick_cand[tick_cand >= x_lo & tick_cand <= x_hi], xlab = "Odds ratio (95% CI)", is_summary = base::rep(FALSE, base::nrow(fp2)), theme = tm_a)
# Bold heading and pooled rows; pooled estimates in blue and interval-specific estimates in red
p2 <- forestploter::edit_plot(p2, row = base::which(f2_kind %in% c("header", "pooled")), col = 1, which = "text", gp = grid::gpar(fontface = "bold"))
p2 <- forestploter::edit_plot(p2, row = base::which(f2_kind == "pooled"), col = 4, which = "ci", gp = grid::gpar(col = "#3B6EA5", fill = "#3B6EA5"))
p2 <- forestploter::edit_plot(p2, row = base::which(f2_kind == "data"), col = 4, which = "ci", gp = grid::gpar(col = "#A83232", fill = "#A83232"))
wh2 <- forestploter::get_wh(plot = p2, unit = "in")
grDevices::cairo_pdf(base::file.path(output_dir, "Figure 2.pdf"), width = wh2[1], height = wh2[2])
base::plot(p2)
grDevices::dev.off()
grDevices::png(base::file.path(output_dir, "Figure 2.png"), width = wh2[1], height = wh2[2], units = "in", res = 300)
base::plot(p2)
grDevices::dev.off()
grDevices::tiff(base::file.path(output_dir, "Figure 2.tif"), width = wh2[1], height = wh2[2], units = "in", res = 300, compression = "lzw")
base::plot(p2)
grDevices::dev.off()
# Figure 2 data
fig2_xlsx <- dplyr::bind_rows(eq_res %>% dplyr::transmute(Direction, Interval, Path, Sample, N, Events, OR = base::round(OR, 4), OR_Lower = base::round(OR_L, 4), OR_Upper = base::round(OR_U, 4), P = base::signif(P, 4), RD = base::round(RD, 4), RD_Lower = base::round(RD_L, 4), RD_Upper = base::round(RD_U, 4), RD_P = base::signif(RD_P, 4)), dplyr::bind_rows(Forward = pool_f, Reverse = pool_r, .id = "Dir") %>% dplyr::transmute(Direction = base::ifelse(Dir == "Forward", "Herpes zoster → persistent headache", "Persistent headache → new-onset herpes zoster"), Interval = "Pooled", Path = "Pooled across intervals", Sample = "Person-intervals", N = Person_intervals, Events, OR = base::round(OR, 4), OR_Lower = base::round(OR_L, 4), OR_Upper = base::round(OR_U, 4), P = base::signif(P, 4), RD = base::round(RD, 4), RD_Lower = base::round(RD_L, 4), RD_Upper = base::round(RD_U, 4), RD_P = base::signif(RD_P, 4), P_Heterogeneity = base::signif(P_het, 4)))
openxlsx::write.xlsx(base::list("Figure 2 data" = fig2_xlsx), base::file.path(output_dir, "Figure 2.xlsx"), rowNames = FALSE)
## Check file for the cross-lagged analyses ----
# P values of all cross-lagged paths of the RI-CLPM
ri_paths <- get_pe(fit_ri_old) %>% dplyr::filter(label %in% c("b1", "b2", "b3", "b4")) %>% dplyr::transmute(label, est = base::round(est, 4), pvalue = base::signif(pvalue, 4), Significant_0.05 = base::ifelse(pvalue < 0.05, "Yes", "No"))
openxlsx::write.xlsx(base::list("Incident HZ coding" = audit, "Panel model admissibility" = tab_s10, "RI-CLPM variances" = tab_s11, "RI-CLPM path P values" = ri_paths, "Panel vs at-risk estimates" = tab_s12, "At-risk regressions" = fig2_xlsx, "Missing data and deaths" = tab_s15), base::file.path(output_dir, "Check_cross_lagged_analyses.xlsx"), rowNames = FALSE)
## Console checks ----
base::print(tab_s9_cross, row.names = FALSE)
base::print(tab_s12, row.names = FALSE)
base::print(tab_s14, row.names = FALSE)
base::print(ri_paths, row.names = FALSE)
base::cat("\nDone: Figure 2.pdf/png/tif/xlsx, Table S8-S15.docx, Check_cross_lagged_analyses.xlsx\n")
