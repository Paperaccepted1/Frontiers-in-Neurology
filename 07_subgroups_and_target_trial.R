# 07_subgroups_and_target_trial.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Subgroup analyses and the exploratory target trial emulation of shingles vaccination.
# Input: output/data/03_HRS_analysis_dataset.RData
# Output (output/results): Figure 4, Supplementary Figure S1, Tables 2 and 3, Supplementary Tables S20-S23, Check_target_trial_emulation.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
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
fmt_ci <- function(e, l, u, d = 2) base::sprintf(base::paste0("%.", d, "f (%.", d, "f, %.", d, "f)"), e, l, u)
# E-value (reciprocal used for RR < 1; E-value of the confidence limit is 1 when the CI includes 1)
evalue <- function(rr) {
  rr <- base::ifelse(rr < 1, 1 / rr, rr)
  rr + base::sqrt(rr * (rr - 1))
}
evalue_ci <- function(l, u) base::ifelse(l > 1, evalue(l), base::ifelse(u < 1, evalue(u), 1))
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
# Save tables to docx (landscape = TRUE for a landscape page)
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
## Subgroup analysis data ----
dm <- HRS_Analysis %>% dplyr::mutate(A = Shingles_9, Y1 = Headache_9, Y2 = Headache_11, Y3 = Headache_13, Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
# Seven subgroup variables (drop = covariate removed when stratifying; continuous age and BMI are kept within age and BMI strata)
sub_vars <- base::list(base::list(name = "Age group", var = "Age_75", levels = c(0, 1), labels = c("<75 years", "≥75 years"), drop = NULL), base::list(name = "Sex", var = "Female", levels = c(1, 0), labels = c("Female", "Male"), drop = "Female"), base::list(name = "Body mass index", var = "BMI_Cat", levels = c("<25.0", "25.0-29.9", ">=30.0"), labels = c("<25.0 kg/m²", "25.0–29.9 kg/m²", "≥30.0 kg/m²"), drop = NULL), base::list(name = "Diabetes", var = "Diabetes_Mellitus", levels = c(0, 1), labels = c("No", "Yes"), drop = "Diabetes_Mellitus"), base::list(name = "Hypertension", var = "Hypertension", levels = c(0, 1), labels = c("No", "Yes"), drop = "Hypertension"), base::list(name = "Heart disease", var = "Heart_Disease", levels = c(0, 1), labels = c("No", "Yes"), drop = "Heart_Disease"), base::list(name = "Chronic lung disease", var = "Chronic_Lung_Disease", levels = c(0, 1), labels = c("No", "Yes"), drop = "Chronic_Lung_Disease"))
## Subgroup analyses (adjusted logistic regression; interaction by likelihood ratio test in the full sample; FDR correction across the seven interaction tests) ----
fit_or <- function(f, dat) {
  m <- stats::glm(f, data = dat, family = stats::binomial())
  co <- base::summary(m)$coefficients
  b <- co["A", 1]
  se <- co["A", 2]
  base::data.frame(N = stats::nobs(m), Events = base::sum(m$y == 1), OR = base::exp(b), L = base::exp(b - 1.96 * se), U = base::exp(b + 1.96 * se), P = co["A", 4])
}
run_sub <- function(dat, y, yb) {
  dd <- dat[stats::complete.cases(dat[, c(y, "A", yb, covs, "Age_75", "BMI_Cat")]), ]
  out <- base::list(base::data.frame(Group = "Overall", Level = "All participants", fit_or(stats::as.formula(base::paste(y, "~ A +", yb, "+", base::paste(covs, collapse = " + "))), dd), P_int = NA_real_))
  for(s in sub_vars) {
    cs <- base::paste(base::setdiff(covs, s$drop), collapse = " + ")
    f_s <- stats::as.formula(base::paste(y, "~ A +", yb, "+", cs))
    m0 <- stats::glm(stats::as.formula(base::paste(y, "~ A +", yb, "+", cs, "+ factor(", s$var, ")")), data = dd, family = stats::binomial())
    m1 <- stats::glm(stats::as.formula(base::paste(y, "~ A +", yb, "+", cs, "+ factor(", s$var, ") + A:factor(", s$var, ")")), data = dd, family = stats::binomial())
    p_int <- stats::anova(m0, m1, test = "LRT")[2, "Pr(>Chi)"]
    for(j in base::seq_along(s$levels)) out[[base::length(out) + 1]] <- base::data.frame(Group = s$name, Level = s$labels[j], fit_or(f_s, dd[dd[[s$var]] == s$levels[j], ]), P_int = p_int)
  }
  res <- dplyr::bind_rows(out)
  q_tab <- res %>% dplyr::filter(Group != "Overall") %>% dplyr::distinct(Group, P_int) %>% dplyr::mutate(FDR_q = stats::p.adjust(P_int, method = "BH"))
  res %>% dplyr::left_join(q_tab, by = c("Group", "P_int"))
}
# Main analysis: persistent headache in 2016 (adjusted for headache in 2008); sensitivity analysis: persistent headache in 2012
sg13 <- run_sub(dm, "Y3", "Y1")
sg11 <- run_sub(dm, "Y2", "Y1")
base::print(sg13 %>% dplyr::mutate(dplyr::across(c(OR, L, U, P, P_int, FDR_q), ~ base::round(.x, 3))), row.names = FALSE)
## Figure 4: forest plot of the subgroup analyses ----
tm_a <- forestploter::forest_theme(base_size = 9, base_family = "Arial", core = list(fg_params = list(hjust = 0, x = 0.01, fontface = "plain"), bg_params = list(fill = c("white", ggplot2::alpha("#F1E4D3", 0.45)))), colhead = list(fg_params = list(hjust = 0, fontface = "bold"), bg_params = list(fill = "#E6D3BC")), refline_gp = grid::gpar(col = "black", lty = "dashed", lwd = 0.8), ci_pch = 18, ci_col = "#333333", ci_fill = "#A83232", ci_lwd = 1.5, footnote_gp = grid::gpar(col = "#636363", fontface = "italic", cex = 0.8), vertline_gp = grid::gpar(col = "#d0d0d0", lty = "solid", lwd = 0.5))
blank_col <- base::paste(base::rep(" ", 24), collapse = " ")
fp_rows <- base::list()
fp_est <- fp_lo <- fp_hi <- base::c()
fp_kind <- base::c()
ov <- sg13[sg13$Group == "Overall", ]
fp_rows[[1]] <- base::data.frame(Subgroup = "Overall", `Events/N` = base::paste0(fmt_n(ov$Events), "/", fmt_n(ov$N)), ` ` = blank_col, `OR (95% CI)` = fmt_ci(ov$OR, ov$L, ov$U), `P for interaction (FDR q)` = "", check.names = FALSE)
fp_est <- c(fp_est, ov$OR)
fp_lo <- c(fp_lo, ov$L)
fp_hi <- c(fp_hi, ov$U)
fp_kind <- c(fp_kind, "overall")
for(g in base::unique(sg13$Group[sg13$Group != "Overall"])) {
  gg <- sg13[sg13$Group == g, ]
  fp_rows[[base::length(fp_rows) + 1]] <- base::data.frame(Subgroup = g, `Events/N` = "", ` ` = blank_col, `OR (95% CI)` = "", `P for interaction (FDR q)` = base::paste0(fmt_p(gg$P_int[1]), " (", fmt_p(gg$FDR_q[1]), ")"), check.names = FALSE)
  fp_est <- c(fp_est, NA)
  fp_lo <- c(fp_lo, NA)
  fp_hi <- c(fp_hi, NA)
  fp_kind <- c(fp_kind, "header")
  fp_rows[[base::length(fp_rows) + 1]] <- base::data.frame(Subgroup = base::paste0("   ", gg$Level), `Events/N` = base::paste0(fmt_n(gg$Events), "/", fmt_n(gg$N)), ` ` = blank_col, `OR (95% CI)` = fmt_ci(gg$OR, gg$L, gg$U), `P for interaction (FDR q)` = "", check.names = FALSE)
  fp_est <- c(fp_est, gg$OR)
  fp_lo <- c(fp_lo, gg$L)
  fp_hi <- c(fp_hi, gg$U)
  fp_kind <- c(fp_kind, base::rep("data", base::nrow(gg)))
}
fp4 <- dplyr::bind_rows(fp_rows)
x_lo <- base::max(0.25, base::floor(base::min(fp_lo, na.rm = TRUE) * 10) / 10)
x_hi <- base::ceiling(base::max(fp_hi, na.rm = TRUE) * 2) / 2
tick_cand <- c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8)
p4 <- forestploter::forest(fp4, est = fp_est, lower = fp_lo, upper = fp_hi, ci_column = 3, ref_line = 1, x_trans = "log", xlim = c(x_lo, x_hi), ticks_at = tick_cand[tick_cand >= x_lo & tick_cand <= x_hi], xlab = "Odds ratio (95% CI)", is_summary = base::rep(FALSE, base::nrow(fp4)), theme = tm_a)
# Bold overall and subgroup heading rows; overall estimates in blue and subgroup estimates in red
p4 <- forestploter::edit_plot(p4, row = base::which(fp_kind %in% c("overall", "header")), col = 1, which = "text", gp = grid::gpar(fontface = "bold"))
p4 <- forestploter::edit_plot(p4, row = base::which(fp_kind == "overall"), col = 3, which = "ci", gp = grid::gpar(col = "#3B6EA5", fill = "#3B6EA5"))
p4 <- forestploter::edit_plot(p4, row = base::which(fp_kind == "data"), col = 3, which = "ci", gp = grid::gpar(col = "#A83232", fill = "#A83232"))
wh4 <- forestploter::get_wh(plot = p4, unit = "in")
grDevices::cairo_pdf(base::file.path(output_dir, "Figure 4.pdf"), width = wh4[1], height = wh4[2])
base::plot(p4)
grDevices::dev.off()
grDevices::png(base::file.path(output_dir, "Figure 4.png"), width = wh4[1], height = wh4[2], units = "in", res = 300)
base::plot(p4)
grDevices::dev.off()
grDevices::tiff(base::file.path(output_dir, "Figure 4.tif"), width = wh4[1], height = wh4[2], units = "in", res = 300, compression = "lzw")
base::plot(p4)
grDevices::dev.off()
# Figure 4 data (main analysis for 2016 and sensitivity analysis for 2012 in one sheet, identified by the Outcome column)
fig4_xlsx <- dplyr::bind_rows(sg13 %>% dplyr::mutate(Outcome = "Persistent headache 2016 (main)"), sg11 %>% dplyr::mutate(Outcome = "Persistent headache 2012 (sensitivity)")) %>% dplyr::transmute(Outcome, Group, Level, N, Events, Event_Rate_Pct = base::round(Events / N * 100, 1), OR = base::round(OR, 3), CI_Lower = base::round(L, 3), CI_Upper = base::round(U, 3), P = base::signif(P, 4), P_Interaction = base::signif(P_int, 4), FDR_q = base::signif(FDR_q, 4))
openxlsx::write.xlsx(base::list("Figure 4 data" = fig4_xlsx), base::file.path(output_dir, "Figure 4.xlsx"), rowNames = FALSE)
## Supplementary Table S20: subgroup analyses ----
fmt_s20 <- function(sg) sg %>% dplyr::transmute(Subgroup = Group, Level, `Events/N` = base::paste0(fmt_n(Events), "/", fmt_n(N)), `Event rate, %` = base::sprintf("%.1f", Events / N * 100), `OR (95% CI)` = fmt_ci(OR, L, U), `P value` = fmt_p(P), `P for interaction` = fmt_p(P_int), `FDR q` = fmt_p(FDR_q)) %>% dplyr::mutate(Subgroup = base::ifelse(base::duplicated(Subgroup), "", Subgroup), `P for interaction` = base::ifelse(Subgroup == "", "", `P for interaction`), `FDR q` = base::ifelse(Subgroup == "", "", `FDR q`))
save_docx(base::list("Persistent headache in 2016 (main analysis)" = fmt_s20(sg13), "Persistent headache in 2012 (sensitivity analysis)" = fmt_s20(sg11)), "Supplementary Table S20. Subgroup analyses of the association between herpes zoster history and persistent headache", base::file.path(output_dir, "Table S20.docx"))
## Target trial data (nested trials with time zero at Waves 10 and 11; vaccination was not recorded at Wave 12) ----
ps_covs <- c("Age_T0_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "Married", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Cancer", "Hypertension", "Heart_Disease", "Chronic_Lung_Disease", "CESD_8", "Any_Pain", "Flu_Shot_9", "Chol_Test_9")
ps_lab <- c(Age_T0_10 = "Age at time zero, years", Female = "Female", Race_Black = "Non-Hispanic Black", Race_Hispanic = "Hispanic", Race_Other = "Other race", Edu_Medium = "Upper secondary or vocational education", Edu_High = "Tertiary education", Married = "Married or partnered", BMI_5 = "Body mass index, kg/m²", Smoking_Current = "Current smoking", Drinking = "Current drinking", Diabetes_Mellitus = "Diabetes", Cancer = "Cancer", Hypertension = "Hypertension", Heart_Disease = "Heart disease", Chronic_Lung_Disease = "Chronic lung disease", CESD_8 = "Depressive symptoms (CESD-8)", Any_Pain = "Often troubled with pain", Flu_Shot_9 = "Influenza vaccination in previous 2 years", Chol_Test_9 = "Cholesterol test in previous 2 years")
tt <- TTE_Nested %>% dplyr::filter(Trial %in% c(10, 11)) %>% dplyr::left_join(HRS_Analysis %>% dplyr::select(ID, Female, Race4, Education, Marital, BMI, Smoking_Current, Drinking, Diabetes_Mellitus, Cancer, Hypertension, Heart_Disease, Chronic_Lung_Disease, CESD_8, Pain_Severity, Flu_Shot_9, Chol_Test_9, Vaccine_11), by = "ID") %>% dplyr::mutate(Age_T0_10 = Age_T0 / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"), Married = base::as.integer(Marital == "Married"), Any_Pain = base::as.integer(Pain_Severity > 0))
base::cat("Person-trials before excluding missing propensity score covariates:", base::nrow(tt), "\n")
tt <- tt[stats::complete.cases(tt[, c("Vaccinated", ps_covs)]), ]
base::cat("Person-trials after exclusion:", base::nrow(tt), "\n")
# Propensity score (main-effects logistic regression)
ps_fit <- function(dat, treat, covars) stats::glm(stats::as.formula(base::paste(treat, "~", base::paste(covars, collapse = " + "))), data = dat, family = stats::binomial())$fitted.values
# Stabilized inverse probability of treatment weights (truncated at percentiles; q = c(0, 1) for no truncation)
add_w <- function(dat, treat, covars, q = c(0.01, 0.99)) {
  ps <- ps_fit(dat, treat, covars)
  pt <- base::mean(dat[[treat]])
  w <- base::ifelse(dat[[treat]] == 1, pt / ps, (1 - pt) / (1 - ps))
  lim <- stats::quantile(w, q)
  base::pmin(base::pmax(w, lim[1]), lim[2])
}
# Overlap weights (1 - ps for the vaccinated and ps for the unvaccinated; exact mean balance under a main-effects logistic propensity score model)
add_ow <- function(dat, treat, covars) {
  ps <- ps_fit(dat, treat, covars)
  base::ifelse(dat[[treat]] == 1, 1 - ps, ps)
}
# Weights estimated within each trial (sw: main analysis, 1st/99th percentile truncation; sw5: 5th/95th; sw0: untruncated; ow: overlap weights)
tt <- tt %>% dplyr::group_by(Trial) %>% dplyr::group_modify(~ {
  .x$sw <- add_w(.x, "Vaccinated", ps_covs)
  .x$sw5 <- add_w(.x, "Vaccinated", ps_covs, c(0.05, 0.95))
  .x$sw0 <- add_w(.x, "Vaccinated", ps_covs, c(0, 1))
  .x$ow <- add_ow(.x, "Vaccinated", ps_covs)
  .x
}) %>% dplyr::ungroup()
t10 <- tt %>% dplyr::filter(Trial == 10)
# Weighted standardized mean difference
smd_w <- function(x, t, w) {
  m1 <- stats::weighted.mean(x[t == 1], w[t == 1])
  m0 <- stats::weighted.mean(x[t == 0], w[t == 0])
  v1 <- base::sum(w[t == 1] * (x[t == 1] - m1)^2) / base::sum(w[t == 1])
  v0 <- base::sum(w[t == 0] * (x[t == 0] - m0)^2) / base::sum(w[t == 0])
  base::abs(m1 - m0) / base::sqrt((v1 + v0) / 2)
}
# Effect estimates (RR from log-link Poisson and RD from linear models with robust variance; clustered by participant when cluster = TRUE)
est_eff <- function(dat, y, treat, wvar = NULL, adj = NULL, cluster = FALSE) {
  dd <- dat[!base::is.na(dat[[y]]) & !base::is.na(dat[[treat]]), ]
  dd$.w <- if(base::is.null(wvar)) 1 else dd[[wvar]]
  des <- survey::svydesign(ids = if(cluster) ~ID else ~1, weights = ~.w, data = dd)
  rhs <- base::paste(c(treat, adj), collapse = " + ")
  m_rr <- survey::svyglm(stats::as.formula(base::paste(y, "~", rhs)), design = des, family = stats::quasipoisson(link = "log"))
  m_rd <- survey::svyglm(stats::as.formula(base::paste(y, "~", rhs)), design = des, family = stats::gaussian())
  b <- stats::coef(m_rr)[treat]
  se <- base::sqrt(stats::vcov(m_rr)[treat, treat])
  rd <- stats::coef(m_rd)[treat]
  rdse <- base::sqrt(stats::vcov(m_rd)[treat, treat])
  g1 <- dd[[treat]] == 1
  base::data.frame(N1 = base::sum(g1), E1 = base::sum(dd[[y]][g1] == 1), N0 = base::sum(!g1), E0 = base::sum(dd[[y]][!g1] == 1), Risk1 = stats::weighted.mean(dd[[y]][g1], dd$.w[g1]), Risk0 = stats::weighted.mean(dd[[y]][!g1], dd$.w[!g1]), RD = rd, RD_L = rd - 1.96 * rdse, RD_U = rd + 1.96 * rdse, RR = base::exp(b), RR_L = base::exp(b - 1.96 * se), RR_U = base::exp(b + 1.96 * se), P = 2 * stats::pnorm(-base::abs(b / se)), row.names = NULL)
}
eff_row <- function(lab, outcome_lab, r) base::data.frame(Analysis = lab, Outcome = outcome_lab, `Comparison group, events/N` = base::paste0(fmt_n(r$E0), "/", fmt_n(r$N0)), `Exposed group, events/N` = base::paste0(fmt_n(r$E1), "/", fmt_n(r$N1)), `Risk, comparison, %` = base::sprintf("%.1f", r$Risk0 * 100), `Risk, exposed, %` = base::sprintf("%.1f", r$Risk1 * 100), `RD, percentage points (95% CI)` = fmt_ci(r$RD * 100, r$RD_L * 100, r$RD_U * 100, 1), `RR (95% CI)` = fmt_ci(r$RR, r$RR_L, r$RR_U), `P value` = fmt_p(r$P), `E-value (CI)` = base::sprintf("%.2f (%.2f)", evalue(r$RR), evalue_ci(r$RR_L, r$RR_U)), check.names = FALSE)
out_lab <- c(HZ_Event_Obs = "New-onset herpes zoster", HA_Event_Obs = "Persistent headache")
## Covariate balance diagnostics ----
# Covariates on their original scale (SMDs of age and BMI in original units)
get_x <- function(dat, v) if(v == "Age_T0_10") dat$Age_T0 else if(v == "BMI_5") dat$BMI else dat[[v]]
# SMDs under each weighting scheme in the trial with time zero at Wave 10
smd_tab <- base::data.frame(var = ps_covs, Characteristic = base::unname(ps_lab[ps_covs]), stringsAsFactors = FALSE) %>% dplyr::rowwise() %>% dplyr::mutate(SMD_Unweighted = smd_w(get_x(t10, var), t10$Vaccinated, base::rep(1, base::nrow(t10))), SMD_IPTW = smd_w(get_x(t10, var), t10$Vaccinated, t10$sw), SMD_IPTW_Untruncated = smd_w(get_x(t10, var), t10$Vaccinated, t10$sw0), SMD_IPTW_5_95 = smd_w(get_x(t10, var), t10$Vaccinated, t10$sw5), SMD_Overlap = smd_w(get_x(t10, var), t10$Vaccinated, t10$ow)) %>% dplyr::ungroup()
# Covariates with SMD > 0.1 under the main weights (adjusted for in one doubly robust analysis)
imb_covs <- smd_tab$var[smd_tab$SMD_IPTW > 0.1]
base::cat("Covariates with SMD > 0.1 under the main weights:", base::paste(smd_tab$Characteristic[smd_tab$SMD_IPTW > 0.1], base::sprintf("(%.3f)", smd_tab$SMD_IPTW[smd_tab$SMD_IPTW > 0.1]), collapse = "; "), "\n")
# Weight distributions
w_desc <- base::data.frame(wvar = c("sw", "sw0", "sw5", "ow"), Weights = c("Stabilized IPTW, truncated 1st/99th percentiles (main)", "Stabilized IPTW, untruncated", "Stabilized IPTW, truncated 5th/95th percentiles", "Overlap weights"), stringsAsFactors = FALSE) %>% dplyr::rowwise() %>% dplyr::mutate(`Vaccinated: mean (min–max)` = base::sprintf("%.2f (%.2f–%.2f)", base::mean(t10[[wvar]][t10$Vaccinated == 1]), base::min(t10[[wvar]][t10$Vaccinated == 1]), base::max(t10[[wvar]][t10$Vaccinated == 1])), `Unvaccinated: mean (min–max)` = base::sprintf("%.2f (%.2f–%.2f)", base::mean(t10[[wvar]][t10$Vaccinated == 0]), base::min(t10[[wvar]][t10$Vaccinated == 0]), base::max(t10[[wvar]][t10$Vaccinated == 0])), `Effective sample size, vaccinated/unvaccinated` = base::sprintf("%.0f/%.0f", base::sum(t10[[wvar]][t10$Vaccinated == 1])^2 / base::sum(t10[[wvar]][t10$Vaccinated == 1]^2), base::sum(t10[[wvar]][t10$Vaccinated == 0])^2 / base::sum(t10[[wvar]][t10$Vaccinated == 0]^2)), `Covariates with weighted SMD > 0.1, n` = base::sum(smd_tab[[c(sw = "SMD_IPTW", sw0 = "SMD_IPTW_Untruncated", sw5 = "SMD_IPTW_5_95", ow = "SMD_Overlap")[[wvar]]]] > 0.1), `Maximum weighted SMD` = base::sprintf("%.3f", base::max(smd_tab[[c(sw = "SMD_IPTW", sw0 = "SMD_IPTW_Untruncated", sw5 = "SMD_IPTW_5_95", ow = "SMD_Overlap")[[wvar]]]]))) %>% dplyr::ungroup() %>% dplyr::select(-wvar)
base::print(w_desc, row.names = FALSE)
## Tables 2 and 3: covariate balance and effect estimates in the trial with time zero at Wave 10 ----
tab2 <- smd_tab %>% dplyr::rowwise() %>% dplyr::mutate(x_raw = base::list(get_x(t10, var)), is_bin = base::all(x_raw %in% c(0, 1)), Unvaccinated = if(is_bin) base::sprintf("%d (%.1f)", base::sum(x_raw[t10$Vaccinated == 0]), base::mean(x_raw[t10$Vaccinated == 0]) * 100) else base::sprintf("%.1f (%.1f)", base::mean(x_raw[t10$Vaccinated == 0]), stats::sd(x_raw[t10$Vaccinated == 0])), Vaccinated = if(is_bin) base::sprintf("%d (%.1f)", base::sum(x_raw[t10$Vaccinated == 1]), base::mean(x_raw[t10$Vaccinated == 1]) * 100) else base::sprintf("%.1f (%.1f)", base::mean(x_raw[t10$Vaccinated == 1]), stats::sd(x_raw[t10$Vaccinated == 1]))) %>% dplyr::ungroup() %>% dplyr::transmute(Characteristic = base::ifelse(is_bin, base::paste0(Characteristic, ", n (%)"), base::paste0(Characteristic, ", mean (SD)")), Unvaccinated, Vaccinated, `Unweighted SMD` = base::sprintf("%.3f", SMD_Unweighted), `Weighted SMD, IPTW (main)` = base::paste0(base::sprintf("%.3f", SMD_IPTW), base::ifelse(SMD_IPTW > 0.1, "*", "")), `Weighted SMD, overlap weights` = base::sprintf("%.3f", SMD_Overlap))
base::names(tab2)[2:3] <- c(base::paste0("Unvaccinated (n = ", fmt_n(base::sum(t10$Vaccinated == 0)), ")"), base::paste0("Newly vaccinated (n = ", fmt_n(base::sum(t10$Vaccinated == 1)), ")"))
t2_res <- base::lapply(base::names(out_lab), function(y) est_eff(t10, y, "Vaccinated", "sw"))
tab3 <- dplyr::bind_rows(base::lapply(base::seq_along(out_lab), function(i) eff_row("Main analysis", out_lab[i], t2_res[[i]]))) %>% dplyr::select(-Analysis)
base::names(tab3)[2:5] <- c("Unvaccinated, events/N", "Newly vaccinated, events/N", "Weighted risk, unvaccinated, %", "Weighted risk, newly vaccinated, %")
base::cat("Maximum SMD under the main weights:", base::max(smd_tab$SMD_IPTW), "| maximum SMD under overlap weights:", base::max(smd_tab$SMD_Overlap), "\n")
save_docx(base::list("Asterisks mark weighted SMD > 0.1 under the main weights" = tab2), "Table 2. Baseline characteristics and covariate balance in the emulated target trial of herpes zoster vaccination with time zero in 2010", base::file.path(output_dir, "Table 2.docx"), landscape = TRUE)
save_docx(base::list(tab3), "Table 3. Effect estimates of herpes zoster vaccination on new-onset herpes zoster and persistent headache in the emulated target trial with time zero in 2010", base::file.path(output_dir, "Table 3.docx"), landscape = TRUE)
## Supplementary Tables S21-S23: alternative specifications, negative controls, trial design, and weight diagnostics ----
# Exclude comparison participants vaccinated by 2012 (per-protocol approximation)
t10_pp <- t10 %>% dplyr::filter(!(Vaccinated == 0 & Vaccine_11 %in% 1))
t10_pp$sw_pp <- add_w(t10_pp, "Vaccinated", ps_covs)
# Restrict to participants vaccinated against influenza in 2008 (similar healthcare use, to examine a healthy vaccinee effect; influenza vaccination removed from the propensity score)
t10_fr <- t10 %>% dplyr::filter(Flu_Shot_9 == 1)
t10_fr$sw_fr <- add_w(t10_fr, "Vaccinated", base::setdiff(ps_covs, "Flu_Shot_9"))
# All analytical specifications (dat = data, w = weights, adj = outcome-model covariates, full = outcome requiring complete follow-up, cl = clustering by participant)
spec_list <- base::list(
  base::list(lab = "Main analysis: stabilized IPTW truncated at 1st/99th percentiles", dat = t10, w = "sw", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Stabilized IPTW without truncation", dat = t10, w = "sw0", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Stabilized IPTW truncated at 5th/95th percentiles", dat = t10, w = "sw5", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Overlap weights", dat = t10, w = "ow", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Covariate adjustment without weighting", dat = t10, w = NULL, adj = ps_covs, full = FALSE, cl = FALSE),
  base::list(lab = "Doubly robust: IPTW plus outcome-model adjustment for all covariates", dat = t10, w = "sw", adj = ps_covs, full = FALSE, cl = FALSE),
  base::list(lab = "Doubly robust: IPTW plus adjustment for covariates with weighted SMD > 0.1", dat = t10, w = "sw", adj = if(base::length(imb_covs) > 0) imb_covs else NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Outcome defined only with complete follow-up to 2016", dat = t10, w = "sw", adj = NULL, full = TRUE, cl = FALSE),
  base::list(lab = "Excluding comparison-group participants vaccinated by 2012", dat = t10_pp, w = "sw_pp", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Restricted to participants vaccinated against influenza in 2008", dat = t10_fr, w = "sw_fr", adj = NULL, full = FALSE, cl = FALSE),
  base::list(lab = "Pooled nested trials (time zero 2010 and 2012)", dat = tt, w = "sw", adj = "factor(Trial)", full = FALSE, cl = TRUE)
)
# Estimates by outcome and specification
spec_raw <- dplyr::bind_rows(base::lapply(base::names(out_lab), function(y) dplyr::bind_rows(base::lapply(spec_list, function(s) base::data.frame(Outcome = out_lab[[y]], Specification = s$lab, est_eff(s$dat, if(s$full) base::sub("_Obs", "", y) else y, "Vaccinated", s$w, s$adj, s$cl))))))
tab_s21_spec <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(spec_raw)), function(i) eff_row(spec_raw$Specification[i], spec_raw$Outcome[i], spec_raw[i, ])))
base::print(spec_raw %>% dplyr::transmute(Outcome, Specification, RR = base::round(RR, 2), RR_L = base::round(RR_L, 2), RR_U = base::round(RR_U, 2), P = base::round(P, 3)), row.names = FALSE)
# Negative controls (shingles vaccination and falls; influenza vaccination in 2008 and herpes zoster or headache)
t10_flu <- t10
t10_flu$sw_flu <- add_w(t10_flu, "Flu_Shot_9", base::setdiff(ps_covs, "Flu_Shot_9"))
tab_s21_negctrl <- dplyr::bind_rows(eff_row("Negative-control outcome: shingles vaccination → falls", "Falls", est_eff(t10, "Fall_Event_Obs", "Vaccinated", "sw")), eff_row("Negative-control exposure: influenza vaccination (2008) → herpes zoster", "New-onset herpes zoster", est_eff(t10_flu, "HZ_Event_Obs", "Flu_Shot_9", "sw_flu")), eff_row("Negative-control exposure: influenza vaccination (2008) → persistent headache", "Persistent headache", est_eff(t10_flu, "HA_Event_Obs", "Flu_Shot_9", "sw_flu")))
# Design and size of the nested trials
tab_s22 <- tt %>% dplyr::group_by(Trial) %>% dplyr::summarise(`Time zero` = base::paste0("Wave ", Trial[1], " (", 2008 + (Trial[1] - 9) * 2, ")"), `Vaccination window` = base::paste0("Wave ", Trial[1] - 1, " to Wave ", Trial[1]), `Eligible, n` = fmt_n(dplyr::n()), `Newly vaccinated, n` = fmt_n(base::sum(Vaccinated == 1)), `HZ events, vaccinated/unvaccinated` = base::paste0(base::sum(HZ_Event_Obs[Vaccinated == 1] %in% 1), "/", base::sum(HZ_Event_Obs[Vaccinated == 0] %in% 1)), `Headache events, vaccinated/unvaccinated` = base::paste0(base::sum(HA_Event_Obs[Vaccinated == 1] %in% 1), "/", base::sum(HA_Event_Obs[Vaccinated == 0] %in% 1)), .groups = "drop") %>% dplyr::mutate(Trial = base::as.character(Trial))
tab_s22 <- dplyr::bind_rows(tab_s22, base::data.frame(Trial = "Pooled (person-trials)", `Time zero` = "—", `Vaccination window` = "—", `Eligible, n` = fmt_n(base::nrow(tt)), `Newly vaccinated, n` = fmt_n(base::sum(tt$Vaccinated == 1)), `HZ events, vaccinated/unvaccinated` = base::paste0(base::sum(tt$HZ_Event_Obs[tt$Vaccinated == 1] %in% 1), "/", base::sum(tt$HZ_Event_Obs[tt$Vaccinated == 0] %in% 1)), `Headache events, vaccinated/unvaccinated` = base::paste0(base::sum(tt$HA_Event_Obs[tt$Vaccinated == 1] %in% 1), "/", base::sum(tt$HA_Event_Obs[tt$Vaccinated == 0] %in% 1)), check.names = FALSE))
# Covariate balance under alternative weighting schemes
tab_s23_smd <- smd_tab %>% dplyr::transmute(Characteristic, `Unweighted` = base::sprintf("%.3f", SMD_Unweighted), `IPTW, 1st/99th (main)` = base::sprintf("%.3f", SMD_IPTW), `IPTW, untruncated` = base::sprintf("%.3f", SMD_IPTW_Untruncated), `IPTW, 5th/95th` = base::sprintf("%.3f", SMD_IPTW_5_95), `Overlap weights` = base::sprintf("%.3f", SMD_Overlap))
save_docx(base::list("Alternative analytical specifications" = tab_s21_spec, "Negative-control analyses" = tab_s21_negctrl), "Supplementary Table S21. Estimates of the emulated target trial of herpes zoster vaccination under alternative analytical specifications and negative-control analyses", base::file.path(output_dir, "Table S21.docx"), landscape = TRUE)
save_docx(base::list(tab_s22), "Supplementary Table S22. Design and size of the nested target trials of herpes zoster vaccination", base::file.path(output_dir, "Table S22.docx"))
save_docx(base::list("Standardized mean differences" = tab_s23_smd, "Weight distributions and balance summary" = w_desc), "Supplementary Table S23. Covariate balance and weight distributions under alternative weighting schemes in the emulated trial with time zero in 2010", base::file.path(output_dir, "Table S23.docx"), landscape = TRUE)
## Supplementary Figure S1: estimates under alternative analytical specifications ----
fs_rows <- base::list()
fs_est <- fs_lo <- fs_hi <- fs_p <- base::c()
fs_kind <- base::c()
for(o in out_lab) {
  sr <- spec_raw[spec_raw$Outcome == o, ]
  fs_rows[[base::length(fs_rows) + 1]] <- base::data.frame(Specification = o, `Vaccinated, events/N` = "", `Unvaccinated, events/N` = "", ` ` = blank_col, `RR (95% CI)` = "", `P value` = "", check.names = FALSE)
  fs_est <- c(fs_est, NA)
  fs_lo <- c(fs_lo, NA)
  fs_hi <- c(fs_hi, NA)
  fs_p <- c(fs_p, NA)
  fs_kind <- c(fs_kind, "header")
  fs_rows[[base::length(fs_rows) + 1]] <- base::data.frame(Specification = base::paste0("   ", sr$Specification), `Vaccinated, events/N` = base::paste0(fmt_n(sr$E1), "/", fmt_n(sr$N1)), `Unvaccinated, events/N` = base::paste0(fmt_n(sr$E0), "/", fmt_n(sr$N0)), ` ` = blank_col, `RR (95% CI)` = fmt_ci(sr$RR, sr$RR_L, sr$RR_U), `P value` = fmt_p(sr$P), check.names = FALSE)
  fs_est <- c(fs_est, sr$RR)
  fs_lo <- c(fs_lo, sr$RR_L)
  fs_hi <- c(fs_hi, sr$RR_U)
  fs_p <- c(fs_p, sr$P)
  fs_kind <- c(fs_kind, base::ifelse(base::grepl("^Main analysis", sr$Specification), "main", "data"))
}
fps <- dplyr::bind_rows(fs_rows)
xs_lo <- base::max(0.1, base::floor(base::min(fs_lo, na.rm = TRUE) * 10) / 10)
xs_hi <- base::ceiling(base::max(fs_hi, na.rm = TRUE) * 2) / 2
tick_s <- c(0.1, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8)
ps1 <- forestploter::forest(fps, est = fs_est, lower = fs_lo, upper = fs_hi, ci_column = 4, ref_line = 1, x_trans = "log", xlim = c(xs_lo, xs_hi), ticks_at = tick_s[tick_s >= xs_lo & tick_s <= xs_hi], xlab = "Risk ratio (95% CI)", is_summary = base::rep(FALSE, base::nrow(fps)), theme = tm_a)
# Bold outcome headings and main-analysis rows; P < 0.05 in red, others in grey, main analysis in blue
ps1 <- forestploter::edit_plot(ps1, row = base::which(fs_kind %in% c("header", "main")), col = 1, which = "text", gp = grid::gpar(fontface = "bold"))
ps1 <- forestploter::edit_plot(ps1, row = base::which(fs_kind == "data" & fs_p < 0.05), col = 4, which = "ci", gp = grid::gpar(col = "#A83232", fill = "#A83232"))
ps1 <- forestploter::edit_plot(ps1, row = base::which(fs_kind == "data" & fs_p >= 0.05), col = 4, which = "ci", gp = grid::gpar(col = "#8C8C8C", fill = "#8C8C8C"))
ps1 <- forestploter::edit_plot(ps1, row = base::which(fs_kind == "main"), col = 4, which = "ci", gp = grid::gpar(col = "#3B6EA5", fill = "#3B6EA5"))
whs <- forestploter::get_wh(plot = ps1, unit = "in")
grDevices::cairo_pdf(base::file.path(output_dir, "Figure S1.pdf"), width = whs[1], height = whs[2])
base::plot(ps1)
grDevices::dev.off()
grDevices::png(base::file.path(output_dir, "Figure S1.png"), width = whs[1], height = whs[2], units = "in", res = 300)
base::plot(ps1)
grDevices::dev.off()
grDevices::tiff(base::file.path(output_dir, "Figure S1.tif"), width = whs[1], height = whs[2], units = "in", res = 300, compression = "lzw")
base::plot(ps1)
grDevices::dev.off()
# Supplementary Figure S1 data
figs1_xlsx <- spec_raw %>% dplyr::transmute(Outcome, Specification, Vaccinated_Events = E1, Vaccinated_N = N1, Unvaccinated_Events = E0, Unvaccinated_N = N0, Risk_Vaccinated = base::round(Risk1, 4), Risk_Unvaccinated = base::round(Risk0, 4), RR = base::round(RR, 3), RR_Lower = base::round(RR_L, 3), RR_Upper = base::round(RR_U, 3), P = base::signif(P, 4), RD = base::round(RD, 4), RD_Lower = base::round(RD_L, 4), RD_Upper = base::round(RD_U, 4))
openxlsx::write.xlsx(base::list("Figure S1 data" = figs1_xlsx), base::file.path(output_dir, "Figure S1.xlsx"), rowNames = FALSE)
## Check file for the target trial emulation ----
openxlsx::write.xlsx(base::list("Covariate balance" = smd_tab %>% dplyr::mutate(dplyr::across(dplyr::starts_with("SMD"), ~ base::round(.x, 3))), "Weight distributions" = w_desc, "Analytical specifications" = figs1_xlsx, "Negative controls" = tab_s21_negctrl), base::file.path(output_dir, "Check_target_trial_emulation.xlsx"), rowNames = FALSE)
## Console checks ----
base::print(tab3, row.names = FALSE)
base::print(tab_s21_spec, row.names = FALSE)
base::print(tab_s21_negctrl, row.names = FALSE)
base::print(tab_s22, row.names = FALSE)
base::print(tab_s23_smd, row.names = FALSE)
base::cat("\nDone: Figure 4.pdf/png/tif/xlsx, Figure S1.pdf/png/tif/xlsx, Table 2.docx, Table 3.docx, Table S20-S23.docx, Check_target_trial_emulation.xlsx\n")
