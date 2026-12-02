# Part 2: bidirectional longitudinal associations between herpes zoster and persistent headache (Figure 2 and Supplementary Tables S6-S10).
# Cross-lagged panel model (CLPM) and random-intercept CLPM (RI-CLPM) estimated by robust maximum likelihood (MLR) with full-information
# maximum likelihood, treating binary variables as continuous (linear probability model).
base::rm(list = base::ls())
library(dplyr)
library(lavaan)
library(survey)
library(ggplot2)
library(patchwork)
library(openxlsx)
library(flextable)
library(officer)
output_dir <- "."
base::load(base::file.path(output_dir, "HRS_analysis_data.RData"))
# Helper functions for formatting and Word output.
fmt_p <- function(p) base::ifelse(base::is.na(p), "", base::ifelse(p < 0.001, "<0.001", base::sprintf("%.3f", p)))
fmt_n <- function(x) base::format(x, big.mark = ",", trim = TRUE)
fmt_ci <- function(e, l, u, d = 3) base::sprintf(base::paste0("%.", d, "f (%.", d, "f, %.", d, "f)"), e, l, u)
three_line <- function(df) {
  bd_thick <- officer::fp_border(color = "black", width = 1.5)
  bd_thin <- officer::fp_border(color = "black", width = 0.75)
  ft <- flextable::flextable(df)
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft, part = "header", border = bd_thick)
  ft <- flextable::hline_bottom(ft, part = "header", border = bd_thin)
  ft <- flextable::hline_bottom(ft, part = "body", border = bd_thick)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1:2, align = "left", part = "all")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}
save_docx <- function(tabs, title, path) {
  doc <- officer::read_docx()
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(title, officer::fp_text(font.family = "Times New Roman", font.size = 10, bold = TRUE))))
  for(i in base::seq_along(tabs)) {
    nm <- if(base::is.null(base::names(tabs))) "" else base::names(tabs)[i]
    if(nm != "") doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(nm, officer::fp_text(font.family = "Times New Roman", font.size = 9, italic = TRUE))))
    doc <- flextable::body_add_flextable(doc, three_line(tabs[[i]]))
  }
  base::print(doc, target = path)
  base::cat("Saved:", path, "\n")
}
# Analysis variables: herpes zoster nodes (X1-X3), persistent headache nodes (Y1-Y3) and baseline covariates.
d <- HRS_Analysis %>% dplyr::mutate(X1 = Shingles_9, X2 = HZ_New_9_11, X3 = HZ_New_11_13, Y1 = Headache_9, Y2 = Headache_11, Y3 = Headache_13, HZ_Cum_13 = dplyr::case_when(HZ_Cum_11 %in% 1 | Shingles_12 %in% 1 | Shingles_13 %in% 1 ~ 1, Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_), Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
cov_lab <- c(Age_10 = "Age (per 10 years)", Female = "Female", Race_Black = "Non-Hispanic Black (vs non-Hispanic White)", Race_Hispanic = "Hispanic (vs non-Hispanic White)", Race_Other = "Other race (vs non-Hispanic White)", Edu_Medium = "Upper secondary or vocational (vs less than upper secondary)", Edu_High = "Tertiary (vs less than upper secondary)", BMI_5 = "Body mass index (per 5 kg/m²)", Smoking_Current = "Current smoking", Drinking = "Current drinking", Diabetes_Mellitus = "Diabetes", Hypertension = "Hypertension", Heart_Disease = "Heart disease", Cancer = "Cancer", Chronic_Lung_Disease = "Chronic lung disease", CESD_8 = "Depressive symptoms (CESD-8, per point)")
eq_lab <- c(Y1 = "Persistent headache (2008)", X1 = "HZ history (2008)", Y2 = "Persistent headache (2012)", X2 = "New-onset HZ (2008–2012)", Y3 = "Persistent headache (2016)", X3 = "New-onset HZ (2012–2016)")
cv <- base::paste(covs, collapse = " + ")
base::cat("Analyzed:", base::nrow(d), "| observed at each node: X2", base::sum(!base::is.na(d$X2)), "Y2", base::sum(!base::is.na(d$Y2)), "X3", base::sum(!base::is.na(d$X3)), "Y3", base::sum(!base::is.na(d$Y3)), "\n")
# Model specification and fitting: CLPM, RI-CLPM and CLPM with cumulative herpes zoster history.
clpm_model <- base::paste(c(base::paste("Y1 ~", cv), base::paste("X1 ~", cv), base::paste("Y2 ~ a1*Y1 + b2*X1 +", cv), base::paste("X2 ~ s1*X1 + b1*Y1 +", cv), base::paste("Y3 ~ a2*Y2 + b4*X2 + c1*X1 +", cv), base::paste("X3 ~ s2*X2 + s3*X1 + b3*Y2 +", cv), "X1 ~~ r1*Y1", "X2 ~~ r2*Y2", "X3 ~~ r3*Y3"), collapse = "\n")
riclpm_model <- base::paste(c("RIx =~ 1*X1 + 1*X2 + 1*X3", "RIy =~ 1*Y1 + 1*Y2 + 1*Y3", "wx1 =~ 1*X1", "wx2 =~ 1*X2", "wx3 =~ 1*X3", "wy1 =~ 1*Y1", "wy2 =~ 1*Y2", "wy3 =~ 1*Y3", "X1 ~~ 0*X1", "X2 ~~ 0*X2", "X3 ~~ 0*X3", "Y1 ~~ 0*Y1", "Y2 ~~ 0*Y2", "Y3 ~~ 0*Y3", "wx2 ~ s1*wx1 + b1*wy1", "wy2 ~ a1*wy1 + b2*wx1", "wx3 ~ s2*wx2 + b3*wy2", "wy3 ~ a2*wy2 + b4*wx2", "wx1 ~~ r1*wy1", "wx2 ~~ r2*wy2", "wx3 ~~ r3*wy3", "wx1 ~~ wx1", "wy1 ~~ wy1", "wx2 ~~ wx2", "wy2 ~~ wy2", "wx3 ~~ wx3", "wy3 ~~ wy3", "RIx ~~ RIx", "RIy ~~ RIy", "RIx ~~ ri*RIy", "RIx ~~ 0*wx1 + 0*wy1", "RIy ~~ 0*wx1 + 0*wy1", base::paste("X1 + X2 + X3 + Y1 + Y2 + Y3 ~", cv)), collapse = "\n")
fit_sem <- function(model, dat) lavaan::sem(model, data = dat, estimator = "MLR", missing = "fiml", fixed.x = TRUE)
fit_clpm <- fit_sem(clpm_model, d)
fit_ri <- fit_sem(riclpm_model, d)
d_cum <- d %>% dplyr::mutate(X2 = HZ_Cum_11, X3 = HZ_Cum_13)
fit_cum <- fit_sem(clpm_model, d_cum)
for(nm in c("fit_clpm", "fit_ri", "fit_cum")) base::cat(nm, "converged:", lavaan::lavInspect(base::get(nm), "converged"), "| admissible solution:", lavaan::lavInspect(base::get(nm), "post.check"), "\n")
# Parameter extraction and model fit indices.
get_pe <- function(fit) lavaan::parameterEstimates(fit, standardized = TRUE) %>% dplyr::filter(label != "", op %in% c("~", "~~")) %>% dplyr::distinct(label, .keep_all = TRUE)
fit_row <- function(fit, name) {
  fm <- lavaan::fitMeasures(fit)
  pick <- function(nms) {
    v <- base::as.numeric(fm[base::intersect(nms, base::names(fm))])
    v <- v[!base::is.na(v)]
    if(base::length(v) > 0) v[1] else NA_real_
  }
  base::data.frame(Model = name, N = fmt_n(lavaan::lavInspect(fit, "ntotal")), `Scaled χ²` = base::sprintf("%.2f", pick(c("chisq.scaled", "chisq"))), df = pick(c("df.scaled", "df")), P = fmt_p(pick(c("pvalue.scaled", "pvalue"))), CFI = base::sprintf("%.3f", pick(c("cfi.robust", "cfi.scaled", "cfi"))), TLI = base::sprintf("%.3f", pick(c("tli.robust", "tli.scaled", "tli"))), `RMSEA (90% CI)` = fmt_ci(pick(c("rmsea.robust", "rmsea.scaled", "rmsea")), pick(c("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower")), pick(c("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper"))), SRMR = base::sprintf("%.3f", pick("srmr")), check.names = FALSE)
}
# Supplementary Table S6: CLPM parameter estimates, within-wave correlations, covariate effects and model fit.
meta6 <- base::data.frame(label = c("b2", "b1", "a1", "s1", "b4", "b3", "a2", "s2", "s3", "c1"), Interval = c(base::rep("2008–2012", 4), base::rep("2012–2016", 4), "2008–2016", "2008–2016"), Path = c("HZ history (2008) → persistent headache (2012)", "Persistent headache (2008) → new-onset HZ (2008–2012)", "Persistent headache (2008) → persistent headache (2012)", "HZ history (2008) → new-onset HZ (2008–2012), structural adjustment", "New-onset HZ (2008–2012) → persistent headache (2016)", "Persistent headache (2012) → new-onset HZ (2012–2016)", "Persistent headache (2012) → persistent headache (2016)", "New-onset HZ (2008–2012) → new-onset HZ (2012–2016), structural adjustment", "HZ history (2008) → new-onset HZ (2012–2016), structural adjustment", "HZ history (2008) → persistent headache (2016), lag-2 adjustment"))
pe_clpm <- get_pe(fit_clpm)
s6a <- meta6 %>% dplyr::left_join(pe_clpm, by = "label") %>% dplyr::transmute(Interval, Path, `b (95% CI)` = fmt_ci(est, ci.lower, ci.upper), SE = base::sprintf("%.3f", se), `P value` = fmt_p(pvalue), `Standardized β` = base::sprintf("%.3f", std.all))
s6b <- pe_clpm %>% dplyr::filter(label %in% c("r1", "r2", "r3")) %>% dplyr::transmute(Year = c("2008", "2012", "2016"), Parameter = c("Correlation between HZ history and persistent headache", "Residual correlation", "Residual correlation"), r = base::sprintf("%.3f", std.all), SE = base::sprintf("%.3f", se), `P value` = fmt_p(pvalue))
s6c <- lavaan::parameterEstimates(fit_clpm, standardized = TRUE) %>% dplyr::filter(op == "~", rhs %in% covs) %>% dplyr::transmute(Outcome = base::unname(eq_lab[lhs]), Covariate = base::unname(cov_lab[rhs]), `b (95% CI)` = fmt_ci(est, ci.lower, ci.upper), `P value` = fmt_p(pvalue), `Standardized β` = base::sprintf("%.3f", std.all))
s6d <- fit_row(fit_clpm, "Cross-lagged panel model")
save_docx(base::list("Panel A. Cross-lagged, autoregressive and structural paths" = s6a, "Panel B. Within-wave correlations" = s6b, "Panel C. Covariate effects" = s6c, "Panel D. Model fit" = s6d), "Supplementary Table S6. Parameter estimates of the cross-lagged panel model for herpes zoster and persistent headache, 2008–2016", base::file.path(output_dir, "Table S6.docx"))
# Supplementary Table S7: comparison of CLPM, RI-CLPM and the alternative herpes zoster definition.
meta7 <- base::data.frame(label = c("b2", "b1", "a1", "b4", "b3", "a2"), Interval = base::rep(c("2008–2012", "2012–2016"), each = 3), Path = base::rep(c("Herpes zoster → persistent headache", "Persistent headache → herpes zoster", "Persistent headache → persistent headache"), 2))
mk7 <- function(fit, nm) {
  out <- get_pe(fit) %>% dplyr::transmute(label, v1 = fmt_ci(est, ci.lower, ci.upper), v2 = fmt_p(pvalue), v3 = base::sprintf("%.3f", std.all))
  base::names(out) <- c("label", base::paste0(nm, ": b (95% CI)"), base::paste0(nm, ": P"), base::paste0(nm, ": β"))
  out
}
s7a <- meta7 %>% dplyr::left_join(mk7(fit_clpm, "CLPM"), by = "label") %>% dplyr::left_join(mk7(fit_ri, "RI-CLPM"), by = "label") %>% dplyr::left_join(mk7(fit_cum, "CLPM, cumulative HZ"), by = "label") %>% dplyr::select(-label)
ri_row <- get_pe(fit_ri) %>% dplyr::filter(label == "ri")
s7a <- dplyr::bind_rows(s7a, base::data.frame(Interval = "—", Path = "Correlation between random intercepts", `RI-CLPM: b (95% CI)` = fmt_ci(ri_row$est, ri_row$ci.lower, ri_row$ci.upper), `RI-CLPM: P` = fmt_p(ri_row$pvalue), `RI-CLPM: β` = base::sprintf("%.3f", ri_row$std.all), check.names = FALSE))
s7a[base::is.na(s7a)] <- "—"
s7b <- dplyr::bind_rows(fit_row(fit_clpm, "CLPM"), fit_row(fit_ri, "RI-CLPM"), fit_row(fit_cum, "CLPM, cumulative HZ"))
save_docx(base::list("Panel A. Cross-lagged and autoregressive paths" = s7a, "Panel B. Model fit" = s7b), "Supplementary Table S7. Standard and random-intercept cross-lagged panel models and an alternative herpes zoster definition", base::file.path(output_dir, "Table S7.docx"))
# Supplementary Table S8: cross-lagged logistic regression for each equation (odds ratios).
logit_or <- function(fml, dat, term) {
  m <- stats::glm(fml, data = dat, family = stats::binomial())
  co <- base::summary(m)$coefficients
  b <- co[term, 1]
  se <- co[term, 2]
  base::data.frame(N = stats::nobs(m), Events = base::sum(m$y == 1), OR = base::exp(b), Low = base::exp(b - 1.96 * se), High = base::exp(b + 1.96 * se), P = co[term, 4])
}
f_fwd1 <- stats::as.formula(base::paste("Y2 ~ X1 + Y1 +", cv))
f_rev1 <- stats::as.formula(base::paste("X2 ~ Y1 +", cv))
f_fwd2 <- stats::as.formula(base::paste("Y3 ~ X2 + Y2 + X1 +", cv))
f_rev2 <- stats::as.formula(base::paste("X3 ~ Y2 +", cv))
f_fwd_inc <- stats::as.formula(base::paste("Y3 ~ X2 + Y2 + Y1 +", cv))
s8_raw <- dplyr::bind_rows(
  base::data.frame(Interval = "2008–2012", Equation = "HZ history (2008) → persistent headache (2012)", Sample = "Full cohort", logit_or(f_fwd1, d, "X1")),
  base::data.frame(Interval = "2008–2012", Equation = "Persistent headache (2008) → new-onset HZ (2008–2012)", Sample = "No HZ history in 2008", logit_or(f_rev1, d %>% dplyr::filter(X1 == 0), "Y1")),
  base::data.frame(Interval = "2012–2016", Equation = "New-onset HZ (2008–2012) → persistent headache (2016)", Sample = "Full cohort", logit_or(f_fwd2, d, "X2")),
  base::data.frame(Interval = "2012–2016", Equation = "Persistent headache (2012) → new-onset HZ (2012–2016)", Sample = "No HZ history by 2012", logit_or(f_rev2, d %>% dplyr::filter(HZ_Cum_11 %in% 0), "Y2")),
  base::data.frame(Interval = "2012–2016", Equation = "New-onset HZ (2008–2012) → persistent headache (2016)", Sample = "No HZ history in 2008 (incident episodes only)", logit_or(f_fwd_inc, d %>% dplyr::filter(X1 == 0), "X2"))
)
s8 <- s8_raw %>% dplyr::transmute(Interval, Equation, Sample, N = fmt_n(N), `Outcome events, n` = fmt_n(Events), `OR (95% CI)` = fmt_ci(OR, Low, High, 2), `P value` = fmt_p(P))
save_docx(base::list(s8), "Supplementary Table S8. Cross-lagged logistic regression of herpes zoster and persistent headache", base::file.path(output_dir, "Table S8.docx"))
# Supplementary Table S9: equality constraints across intervals tested with Satorra-Bentler scaled chi-square difference tests.
lrt_row <- function(free, con, model, constraint) {
  t <- lavaan::lavTestLRT(free, con)
  base::data.frame(Model = model, Constraint = constraint, `Scaled Δχ²` = base::sprintf("%.2f", t[2, "Chisq diff"]), `Δdf` = t[2, "Df diff"], `P value` = fmt_p(t[2, "Pr(>Chisq)"]), check.names = FALSE)
}
fit_clpm_eq_f <- fit_sem(base::paste(clpm_model, "b2 == b4", sep = "\n"), d)
fit_clpm_eq_r <- fit_sem(base::paste(clpm_model, "b1 == b3", sep = "\n"), d)
fit_ri_eq_a <- fit_sem(base::paste(riclpm_model, "s1 == s2", "a1 == a2", sep = "\n"), d)
fit_ri_eq_c <- fit_sem(base::paste(riclpm_model, "b1 == b3", "b2 == b4", sep = "\n"), d)
fit_ri_eq_all <- fit_sem(base::paste(riclpm_model, "s1 == s2", "a1 == a2", "b1 == b3", "b2 == b4", sep = "\n"), d)
s9a <- dplyr::bind_rows(lrt_row(fit_clpm, fit_clpm_eq_f, "CLPM", "HZ → headache equal across intervals (b2 = b4)"), lrt_row(fit_clpm, fit_clpm_eq_r, "CLPM", "Headache → HZ equal across intervals (b1 = b3)"), lrt_row(fit_ri, fit_ri_eq_a, "RI-CLPM", "Autoregressive paths equal across intervals"), lrt_row(fit_ri, fit_ri_eq_c, "RI-CLPM", "Cross-lagged paths equal across intervals"), lrt_row(fit_ri, fit_ri_eq_all, "RI-CLPM", "All paths equal across intervals"))
s9b <- get_pe(fit_ri_eq_c) %>% dplyr::filter(label %in% c("b2", "b1")) %>% dplyr::transmute(Path = base::ifelse(label == "b2", "Herpes zoster → persistent headache (pooled)", "Persistent headache → herpes zoster (pooled)"), `b (95% CI)` = fmt_ci(est, ci.lower, ci.upper), `P value` = fmt_p(pvalue), `Standardized β (2008–2012 interval)` = base::sprintf("%.3f", std.all))
save_docx(base::list("Panel A. Scaled chi-square difference tests against the freely estimated model" = s9a, "Panel B. RI-CLPM cross-lagged paths constrained equal across intervals" = s9b), "Supplementary Table S9. Nested model comparisons of path constraints", base::file.path(output_dir, "Table S9.docx"))
# Supplementary Table S10: sensitivity analyses for missing outcome data and deaths (2008-2012 interval).
f_vars <- c("Y2", "X1", "Y1", covs)
r_vars <- c("X2", "Y1", covs)
cc <- function(dat, v) dat[stats::complete.cases(dat[, v]), , drop = FALSE]
svy_or <- function(fml, dat, wvar, term) {
  des <- survey::svydesign(ids = ~1, weights = stats::as.formula(base::paste0("~", wvar)), data = dat)
  m <- survey::svyglm(fml, design = des, family = stats::quasibinomial())
  co <- base::summary(m)$coefficients
  b <- co[term, 1]
  se <- co[term, 2]
  base::data.frame(N = base::nrow(dat), Events = base::sum(dat[[base::all.vars(fml)[1]]] == 1), OR = base::exp(b), Low = base::exp(b - 1.96 * se), High = base::exp(b + 1.96 * se), P = co[term, 4])
}
ipcw_dat <- function(dat, outcome, preds) {
  a <- dat %>% dplyr::filter(Status_11 != "Dead")
  a$R <- base::as.integer(!base::is.na(a[[outcome]]))
  pm <- stats::glm(stats::as.formula(base::paste("R ~", base::paste(preds, collapse = " + "))), data = a, family = stats::binomial())
  a$ipcw <- base::mean(a$R) / stats::predict(pm, type = "response")
  a %>% dplyr::filter(R == 1)
}
d_r <- d %>% dplyr::filter(X1 == 0)
sens_row <- function(lab, fwd, rev) base::data.frame(Analysis = lab, `Forward: N` = fmt_n(fwd$N), `Forward: OR (95% CI)` = fmt_ci(fwd$OR, fwd$Low, fwd$High, 2), `Forward: P` = fmt_p(fwd$P), `Reverse: N` = fmt_n(rev$N), `Reverse: OR (95% CI)` = fmt_ci(rev$OR, rev$Low, rev$High, 2), `Reverse: P` = fmt_p(rev$P), check.names = FALSE)
s10 <- dplyr::bind_rows(
  sens_row("Complete cases (observed 2012 outcome)", logit_or(f_fwd1, cc(d, f_vars), "X1"), logit_or(f_rev1, cc(d_r, r_vars), "Y1")),
  sens_row("Excluding participants with imputed covariates", logit_or(f_fwd1, cc(d %>% dplyr::filter(Imputed_Any == 0), f_vars), "X1"), logit_or(f_rev1, cc(d_r %>% dplyr::filter(Imputed_Any == 0), r_vars), "Y1")),
  sens_row("Self-reported 2012 interviews only", logit_or(f_fwd1, cc(d %>% dplyr::filter(!(Proxy_11 %in% c(1, 2))), f_vars), "X1"), logit_or(f_rev1, cc(d_r %>% dplyr::filter(!(Proxy_11 %in% c(1, 2))), r_vars), "Y1")),
  sens_row("HRS respondent weights", svy_or(f_fwd1, cc(d %>% dplyr::filter(Weight_Resp_9 > 0), c(f_vars, "Weight_Resp_9")), "Weight_Resp_9", "X1"), svy_or(f_rev1, cc(d_r %>% dplyr::filter(Weight_Resp_9 > 0), c(r_vars, "Weight_Resp_9")), "Weight_Resp_9", "Y1")),
  sens_row("Inverse probability of censoring weights (survivors)", svy_or(f_fwd1, cc(ipcw_dat(d, "Y2", c("X1", "Y1", covs)), c(f_vars, "ipcw")), "ipcw", "X1"), svy_or(f_rev1, cc(ipcw_dat(d_r, "X2", c("Y1", covs)), c(r_vars, "ipcw")), "ipcw", "Y1")),
  sens_row("Hypothetical bound: all deaths assigned outcome = 0", logit_or(f_fwd1, cc(d %>% dplyr::mutate(Y2 = base::ifelse(Status_11 == "Dead" & base::is.na(Y2), 0, Y2)), f_vars), "X1"), logit_or(f_rev1, cc(d_r %>% dplyr::mutate(X2 = base::ifelse(Status_11 == "Dead" & base::is.na(X2), 0, X2)), r_vars), "Y1")),
  sens_row("Hypothetical bound: all deaths assigned outcome = 1", logit_or(f_fwd1, cc(d %>% dplyr::mutate(Y2 = base::ifelse(Status_11 == "Dead" & base::is.na(Y2), 1, Y2)), f_vars), "X1"), logit_or(f_rev1, cc(d_r %>% dplyr::mutate(X2 = base::ifelse(Status_11 == "Dead" & base::is.na(X2), 1, X2)), r_vars), "Y1"))
)
save_docx(base::list(s10), "Supplementary Table S10. Sensitivity analyses for missing outcome data and deaths, 2008–2012 interval", base::file.path(output_dir, "Table S10.docx"))
# Figure 2: path diagrams with standardized coefficients for the CLPM and the RI-CLPM, and the corresponding data file.
type_lv <- c("Herpes zoster → persistent headache", "Persistent headache → herpes zoster", "Persistent headache autoregressive", "Within-wave correlation")
type_col <- stats::setNames(c("#A83232", "#5E4B8B", "#3D7A5A", "#3B6EA5"), type_lv)
type_lty <- stats::setNames(c("solid", "solid", "solid", "dotted"), type_lv)
p_expr <- function(p) base::ifelse(p < 0.001, 'paste(italic(P), " < 0.001")', base::sprintf('paste(italic(P), " = %.3f")', p))
node_df <- base::data.frame(x = c(1, 3, 5, 1, 3, 5), y = c(2, 2, 2, 1, 1, 1), lab = c("HZ history", "New-onset HZ\n2008–2012", "New-onset HZ\n2012–2016", "Persistent\nheadache", "Persistent\nheadache", "Persistent\nheadache"), Node = base::rep(c("HZ", "Headache"), each = 3))
seg_df <- base::data.frame(x = c(1.42, 3.42, 1.42, 3.42, 1.42, 3.42), y = c(1, 1, 1.82, 1.82, 1.18, 1.18), xend = c(2.58, 4.58, 2.58, 4.58, 2.58, 4.58), yend = c(1, 1, 1.18, 1.18, 1.82, 1.82), Type = base::factor(base::rep(type_lv[c(3, 1, 2)], each = 2), levels = type_lv))
cor_df <- base::data.frame(x = c(1, 3, 5), y = 1.2, xend = c(1, 3, 5), yend = 1.8, Type = base::factor(type_lv[4], levels = type_lv))
path_plot <- function(fit, ttl) {
  pe <- get_pe(fit)
  g <- function(l) pe[pe$label == l, ]
  lab_df <- base::data.frame(x = c(2, 4, 1.68, 3.68, 1.68, 3.68, 1.22, 3.22, 5.22), y = c(0.8, 0.8, 1.69, 1.69, 1.31, 1.31, 1.5, 1.5, 1.5), Type = base::factor(type_lv[c(3, 3, 1, 1, 2, 2, 4, 4, 4)], levels = type_lv), lab = c(base::sprintf('atop(paste(beta, " = %.3f"), %s)', c(g("a1")$std.all, g("a2")$std.all, g("b2")$std.all, g("b4")$std.all, g("b1")$std.all, g("b3")$std.all), p_expr(c(g("a1")$pvalue, g("a2")$pvalue, g("b2")$pvalue, g("b4")$pvalue, g("b1")$pvalue, g("b3")$pvalue))), base::sprintf('paste(italic(r), " = %.3f")', c(g("r1")$std.all, g("r2")$std.all, g("r3")$std.all))), hj = c(base::rep(0.5, 6), base::rep(0, 3)))
  ggplot2::ggplot() +
    ggplot2::geom_segment(data = seg_df, ggplot2::aes(x = x, y = y, xend = xend, yend = yend, color = Type, linetype = Type), linewidth = 1, arrow = grid::arrow(length = grid::unit(0.22, "cm"), type = "closed")) +
    ggplot2::geom_segment(data = cor_df, ggplot2::aes(x = x, y = y, xend = xend, yend = yend, color = Type, linetype = Type), linewidth = 0.8, arrow = grid::arrow(length = grid::unit(0.15, "cm"), type = "closed", ends = "both")) +
    ggplot2::geom_rect(data = node_df, ggplot2::aes(xmin = x - 0.42, xmax = x + 0.42, ymin = y - 0.2, ymax = y + 0.2, fill = Node), color = "black", linewidth = 0.5, show.legend = FALSE) +
    ggplot2::geom_text(data = node_df, ggplot2::aes(x = x, y = y, label = lab), size = 3.3, lineheight = 0.9) +
    ggplot2::geom_label(data = lab_df, ggplot2::aes(x = x, y = y, label = lab, color = Type, hjust = hj), parse = TRUE, size = 2.9, fill = "white", label.size = 0, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = c(HZ = "#F2DCD7", Headache = "#DCE9E1")) +
    ggplot2::scale_color_manual(values = type_col, breaks = type_lv, name = NULL, drop = FALSE) +
    ggplot2::scale_linetype_manual(values = type_lty, breaks = type_lv, name = NULL, drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = c(1, 3, 5), labels = c("2008", "2012", "2016"), limits = c(0.45, 5.75)) +
    ggplot2::scale_y_continuous(limits = c(0.6, 2.3)) +
    ggplot2::labs(title = ttl, x = "Survey year", y = NULL) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), panel.border = ggplot2::element_rect(color = "black", fill = NA), axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(size = 10, color = "black"), plot.title = ggplot2::element_text(size = 12, face = "bold", hjust = 0.5), legend.background = ggplot2::element_blank(), legend.key = ggplot2::element_blank(), legend.text = ggplot2::element_text(size = 9))
}
p_a <- path_plot(fit_clpm, "Cross-lagged panel model")
p_b <- path_plot(fit_ri, "Random-intercept cross-lagged panel model (within-person)")
fig2 <- (p_a / p_b) + patchwork::plot_layout(guides = "collect") + patchwork::plot_annotation(tag_levels = "A") & ggplot2::theme(legend.position = "bottom", plot.tag = ggplot2::element_text(size = 14, face = "bold"), plot.tag.position = c(0, 1))
print(fig2)
ggplot2::ggsave(base::file.path(output_dir, "Figure 2.pdf"), fig2, width = 10, height = 9.5, device = grDevices::cairo_pdf)
ggplot2::ggsave(base::file.path(output_dir, "Figure 2.png"), fig2, width = 10, height = 9.5, dpi = 300)
ggplot2::ggsave(base::file.path(output_dir, "Figure 2.tif"), fig2, width = 10, height = 9.5, dpi = 300, compression = "lzw")
fig2_xlsx <- dplyr::bind_rows(base::lapply(base::list(CLPM = fit_clpm, `RI-CLPM` = fit_ri), function(f) get_pe(f) %>% dplyr::filter(label %in% c("b2", "b1", "a1", "b4", "b3", "a2", "r1", "r2", "r3"))), .id = "Model") %>% dplyr::left_join(base::data.frame(label = c("b2", "b1", "a1", "b4", "b3", "a2", "r1", "r2", "r3"), Interval = c(base::rep("2008–2012", 3), base::rep("2012–2016", 3), "2008", "2012", "2016"), Path = c(type_lv[c(1, 2, 3)], type_lv[c(1, 2, 3)], base::rep(type_lv[4], 3))), by = "label") %>% dplyr::transmute(Model, Interval, Path, b = base::round(est, 4), SE = base::round(se, 4), CI_Lower = base::round(ci.lower, 4), CI_Upper = base::round(ci.upper, 4), P = base::signif(pvalue, 4), Std_Beta = base::round(std.all, 4))
openxlsx::write.xlsx(base::list("Figure 2 data" = fig2_xlsx), base::file.path(output_dir, "Figure 2.xlsx"), rowNames = FALSE)
# Console output of the main results.
base::print(fig2_xlsx, row.names = FALSE)
base::print(s7b, row.names = FALSE)
base::print(s8, row.names = FALSE)
base::print(s9a, row.names = FALSE)
base::print(s10, row.names = FALSE)
base::cat("\nPart 2 completed: Figure 2.pdf/png/tif/xlsx, Table S6-S10.docx\n")
