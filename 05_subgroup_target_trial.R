# Part 4: subgroup analyses and exploratory target trial emulation of herpes zoster vaccination (Figure 4, Table 2 and Supplementary Tables S13-S14).
base::rm(list = base::ls())
library(dplyr)
library(survey)
library(forestploter)
library(grid)
library(openxlsx)
library(flextable)
library(officer)
output_dir <- "."
base::load(base::file.path(output_dir, "HRS_analysis_data.RData"))
# Helper functions for formatting, E-values and Word output.
fmt_p <- function(p) base::ifelse(base::is.na(p), "", base::ifelse(p < 0.001, "<0.001", base::sprintf("%.3f", p)))
fmt_n <- function(x) base::format(x, big.mark = ",", trim = TRUE)
fmt_ci <- function(e, l, u, d = 2) base::sprintf(base::paste0("%.", d, "f (%.", d, "f, %.", d, "f)"), e, l, u)
evalue <- function(rr) {
  rr <- base::ifelse(rr < 1, 1 / rr, rr)
  rr + base::sqrt(rr * (rr - 1))
}
evalue_ci <- function(l, u) base::ifelse(l > 1, evalue(l), base::ifelse(u < 1, evalue(u), 1))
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
# Subgroup analyses: adjusted logistic regression within subgroups, likelihood ratio tests for interaction and Benjamini-Hochberg FDR correction
# across seven interaction tests; persistent headache in 2016 (main) and 2012 (sensitivity).
dm <- HRS_Analysis %>% dplyr::mutate(A = Shingles_9, Y1 = Headache_9, Y2 = Headache_11, Y3 = Headache_13, Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
sub_vars <- base::list(base::list(name = "Age group", var = "Age_75", levels = c(0, 1), labels = c("<75 years", "≥75 years"), drop = NULL), base::list(name = "Sex", var = "Female", levels = c(1, 0), labels = c("Female", "Male"), drop = "Female"), base::list(name = "Body mass index", var = "BMI_Cat", levels = c("<25.0", "25.0-29.9", ">=30.0"), labels = c("<25.0 kg/m²", "25.0–29.9 kg/m²", "≥30.0 kg/m²"), drop = NULL), base::list(name = "Diabetes", var = "Diabetes_Mellitus", levels = c(0, 1), labels = c("No", "Yes"), drop = "Diabetes_Mellitus"), base::list(name = "Hypertension", var = "Hypertension", levels = c(0, 1), labels = c("No", "Yes"), drop = "Hypertension"), base::list(name = "Heart disease", var = "Heart_Disease", levels = c(0, 1), labels = c("No", "Yes"), drop = "Heart_Disease"), base::list(name = "Chronic lung disease", var = "Chronic_Lung_Disease", levels = c(0, 1), labels = c("No", "Yes"), drop = "Chronic_Lung_Disease"))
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
sg13 <- run_sub(dm, "Y3", "Y1")
sg11 <- run_sub(dm, "Y2", "Y1")
base::print(sg13 %>% dplyr::mutate(dplyr::across(c(OR, L, U, P, P_int, FDR_q), ~ base::round(.x, 3))), row.names = FALSE)
# Figure 4: forest plot of the subgroup analyses, and the corresponding data file.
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
fig4_xlsx <- dplyr::bind_rows(sg13 %>% dplyr::mutate(Outcome = "Persistent headache 2016 (main)"), sg11 %>% dplyr::mutate(Outcome = "Persistent headache 2012 (sensitivity)")) %>% dplyr::transmute(Outcome, Group, Level, N, Events, Event_Rate_Pct = base::round(Events / N * 100, 1), OR = base::round(OR, 3), CI_Lower = base::round(L, 3), CI_Upper = base::round(U, 3), P = base::signif(P, 4), P_Interaction = base::signif(P_int, 4), FDR_q = base::signif(FDR_q, 4))
openxlsx::write.xlsx(base::list("Figure 4 data" = fig4_xlsx), base::file.path(output_dir, "Figure 4.xlsx"), rowNames = FALSE)
# Supplementary Table S13: numerical subgroup results and interaction tests.
s13_fmt <- function(sg) sg %>% dplyr::transmute(Subgroup = Group, Level, `Events/N` = base::paste0(fmt_n(Events), "/", fmt_n(N)), `Event rate, %` = base::sprintf("%.1f", Events / N * 100), `OR (95% CI)` = fmt_ci(OR, L, U), `P value` = fmt_p(P), `P for interaction` = fmt_p(P_int), `FDR q` = fmt_p(FDR_q)) %>% dplyr::mutate(Subgroup = base::ifelse(base::duplicated(Subgroup), "", Subgroup), `P for interaction` = base::ifelse(Subgroup == "", "", `P for interaction`), `FDR q` = base::ifelse(Subgroup == "", "", `FDR q`))
save_docx(base::list("Panel A. Persistent headache in 2016 (main analysis)" = s13_fmt(sg13), "Panel B. Persistent headache in 2012 (sensitivity analysis)" = s13_fmt(sg11)), "Supplementary Table S13. Subgroup analyses of the association between herpes zoster history and persistent headache", base::file.path(output_dir, "Table S13.docx"))
# Target trial emulation: nested trials with time zero at Waves 10 and 11, stabilized inverse probability of treatment weights truncated at
# percentiles, modified Poisson regression for risk ratios and linear regression for risk differences with robust variance.
ps_covs <- c("Age_T0_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "Married", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Cancer", "Hypertension", "Heart_Disease", "Chronic_Lung_Disease", "CESD_8", "Any_Pain", "Flu_Shot_9", "Chol_Test_9")
ps_lab <- c(Age_T0_10 = "Age at time zero, years", Female = "Female", Race_Black = "Non-Hispanic Black", Race_Hispanic = "Hispanic", Race_Other = "Other race", Edu_Medium = "Upper secondary or vocational education", Edu_High = "Tertiary education", Married = "Married or partnered", BMI_5 = "Body mass index, kg/m²", Smoking_Current = "Current smoking", Drinking = "Current drinking", Diabetes_Mellitus = "Diabetes", Cancer = "Cancer", Hypertension = "Hypertension", Heart_Disease = "Heart disease", Chronic_Lung_Disease = "Chronic lung disease", CESD_8 = "Depressive symptoms (CESD-8)", Any_Pain = "Often troubled with pain", Flu_Shot_9 = "Influenza vaccination in previous 2 years", Chol_Test_9 = "Cholesterol test in previous 2 years")
tt <- TTE_Nested %>% dplyr::filter(Trial %in% c(10, 11)) %>% dplyr::left_join(HRS_Analysis %>% dplyr::select(ID, Female, Race4, Education, Marital, BMI, Smoking_Current, Drinking, Diabetes_Mellitus, Cancer, Hypertension, Heart_Disease, Chronic_Lung_Disease, CESD_8, Pain_Severity, Flu_Shot_9, Chol_Test_9, Vaccine_11), by = "ID") %>% dplyr::mutate(Age_T0_10 = Age_T0 / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"), Married = base::as.integer(Marital == "Married"), Any_Pain = base::as.integer(Pain_Severity > 0))
base::cat("Person-trials before excluding missing propensity score covariates:", base::nrow(tt), "\n")
tt <- tt[stats::complete.cases(tt[, c("Vaccinated", ps_covs)]), ]
base::cat("Person-trials after exclusion:", base::nrow(tt), "\n")
add_w <- function(dat, treat, covars, q = c(0.01, 0.99)) {
  ps <- stats::glm(stats::as.formula(base::paste(treat, "~", base::paste(covars, collapse = " + "))), data = dat, family = stats::binomial())$fitted.values
  pt <- base::mean(dat[[treat]])
  w <- base::ifelse(dat[[treat]] == 1, pt / ps, (1 - pt) / (1 - ps))
  lim <- stats::quantile(w, q)
  base::pmin(base::pmax(w, lim[1]), lim[2])
}
tt <- tt %>% dplyr::group_by(Trial) %>% dplyr::group_modify(~ {
  .x$sw <- add_w(.x, "Vaccinated", ps_covs)
  .x$sw5 <- add_w(.x, "Vaccinated", ps_covs, c(0.05, 0.95))
  .x
}) %>% dplyr::ungroup()
t10 <- tt %>% dplyr::filter(Trial == 10)
smd_w <- function(x, t, w) {
  m1 <- stats::weighted.mean(x[t == 1], w[t == 1])
  m0 <- stats::weighted.mean(x[t == 0], w[t == 0])
  v1 <- base::sum(w[t == 1] * (x[t == 1] - m1)^2) / base::sum(w[t == 1])
  v0 <- base::sum(w[t == 0] * (x[t == 0] - m0)^2) / base::sum(w[t == 0])
  base::abs(m1 - m0) / base::sqrt((v1 + v0) / 2)
}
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
# Table 2: baseline balance and effect estimates for the trial with time zero at Wave 10.
bal <- base::data.frame(Characteristic = base::unname(ps_lab[ps_covs]), var = ps_covs) %>% dplyr::rowwise() %>% dplyr::mutate(x_raw = base::list(if(var == "Age_T0_10") t10$Age_T0 else if(var == "BMI_5") t10$BMI else t10[[var]]), is_bin = base::all(x_raw %in% c(0, 1)), Unvaccinated = if(is_bin) base::sprintf("%d (%.1f)", base::sum(x_raw[t10$Vaccinated == 0]), base::mean(x_raw[t10$Vaccinated == 0]) * 100) else base::sprintf("%.1f (%.1f)", base::mean(x_raw[t10$Vaccinated == 0]), stats::sd(x_raw[t10$Vaccinated == 0])), Vaccinated = if(is_bin) base::sprintf("%d (%.1f)", base::sum(x_raw[t10$Vaccinated == 1]), base::mean(x_raw[t10$Vaccinated == 1]) * 100) else base::sprintf("%.1f (%.1f)", base::mean(x_raw[t10$Vaccinated == 1]), stats::sd(x_raw[t10$Vaccinated == 1])), `Unweighted SMD` = base::sprintf("%.3f", smd_w(x_raw, t10$Vaccinated, base::rep(1, base::nrow(t10)))), `Weighted SMD` = base::sprintf("%.3f", smd_w(x_raw, t10$Vaccinated, t10$sw))) %>% dplyr::ungroup() %>% dplyr::mutate(Characteristic = base::ifelse(is_bin, base::paste0(Characteristic, ", n (%)"), base::paste0(Characteristic, ", mean (SD)"))) %>% dplyr::select(Characteristic, Unvaccinated, Vaccinated, `Unweighted SMD`, `Weighted SMD`)
base::names(bal)[2:3] <- c(base::paste0("Unvaccinated (n = ", fmt_n(base::sum(t10$Vaccinated == 0)), ")"), base::paste0("Newly vaccinated (n = ", fmt_n(base::sum(t10$Vaccinated == 1)), ")"))
t2_res <- base::lapply(base::names(out_lab), function(y) est_eff(t10, y, "Vaccinated", "sw"))
t2b <- dplyr::bind_rows(base::lapply(base::seq_along(out_lab), function(i) eff_row("Main analysis", out_lab[i], t2_res[[i]]))) %>% dplyr::select(-Analysis)
base::names(t2b)[2:5] <- c("Unvaccinated, events/N", "Newly vaccinated, events/N", "Weighted risk, unvaccinated, %", "Weighted risk, newly vaccinated, %")
base::cat("Maximum weighted SMD, single trial:", base::max(base::as.numeric(bal$`Weighted SMD`)), "\n")
save_docx(base::list("Panel A. Baseline characteristics and covariate balance after inverse probability of treatment weighting" = bal, "Panel B. Effect estimates" = t2b), "Table 2. Exploratory target trial emulation of herpes zoster vaccination with time zero at Wave 10 (2010)", base::file.path(output_dir, "Table 2.docx"), landscape = TRUE)
# Supplementary Table S14: robustness analyses, negative controls, nested trial design and pooled estimates.
t10_pp <- t10 %>% dplyr::filter(!(Vaccinated == 0 & Vaccine_11 %in% 1))
t10_pp$sw_pp <- add_w(t10_pp, "Vaccinated", ps_covs)
s14a <- dplyr::bind_rows(base::lapply(base::names(out_lab), function(y) {
  y_full <- base::sub("_Obs", "", y)
  dplyr::bind_rows(eff_row("Main analysis (weights truncated at 1st/99th percentiles)", out_lab[y], est_eff(t10, y, "Vaccinated", "sw")), eff_row("Weights truncated at 5th/95th percentiles", out_lab[y], est_eff(t10, y, "Vaccinated", "sw5")), eff_row("Covariate adjustment without weighting", out_lab[y], est_eff(t10, y, "Vaccinated", NULL, ps_covs)), eff_row("Outcome defined only with complete follow-up to 2016", out_lab[y], est_eff(t10, y_full, "Vaccinated", "sw")), eff_row("Excluding comparison-group participants vaccinated by 2012", out_lab[y], est_eff(t10_pp, y, "Vaccinated", "sw_pp")))
}))
t10_flu <- t10
t10_flu$sw_flu <- add_w(t10_flu, "Flu_Shot_9", base::setdiff(ps_covs, "Flu_Shot_9"))
s14b <- dplyr::bind_rows(eff_row("Negative-control outcome: shingles vaccination → falls", "Falls", est_eff(t10, "Fall_Event_Obs", "Vaccinated", "sw")), eff_row("Negative-control exposure: influenza vaccination (2008) → herpes zoster", "New-onset herpes zoster", est_eff(t10_flu, "HZ_Event_Obs", "Flu_Shot_9", "sw_flu")), eff_row("Negative-control exposure: influenza vaccination (2008) → persistent headache", "Persistent headache", est_eff(t10_flu, "HA_Event_Obs", "Flu_Shot_9", "sw_flu")))
s14c <- tt %>% dplyr::group_by(Trial) %>% dplyr::summarise(`Time zero` = base::paste0("Wave ", Trial[1], " (", 2008 + (Trial[1] - 9) * 2, ")"), `Vaccination window` = base::paste0("Wave ", Trial[1] - 1, " to Wave ", Trial[1]), `Eligible, n` = fmt_n(dplyr::n()), `Newly vaccinated, n` = fmt_n(base::sum(Vaccinated == 1)), `HZ events, vaccinated/unvaccinated` = base::paste0(base::sum(HZ_Event_Obs[Vaccinated == 1] %in% 1), "/", base::sum(HZ_Event_Obs[Vaccinated == 0] %in% 1)), `Headache events, vaccinated/unvaccinated` = base::paste0(base::sum(HA_Event_Obs[Vaccinated == 1] %in% 1), "/", base::sum(HA_Event_Obs[Vaccinated == 0] %in% 1)), .groups = "drop") %>% dplyr::mutate(Trial = base::as.character(Trial))
s14c <- dplyr::bind_rows(s14c, base::data.frame(Trial = "Pooled (person-trials)", `Time zero` = "—", `Vaccination window` = "—", `Eligible, n` = fmt_n(base::nrow(tt)), `Newly vaccinated, n` = fmt_n(base::sum(tt$Vaccinated == 1)), `HZ events, vaccinated/unvaccinated` = base::paste0(base::sum(tt$HZ_Event_Obs[tt$Vaccinated == 1] %in% 1), "/", base::sum(tt$HZ_Event_Obs[tt$Vaccinated == 0] %in% 1)), `Headache events, vaccinated/unvaccinated` = base::paste0(base::sum(tt$HA_Event_Obs[tt$Vaccinated == 1] %in% 1), "/", base::sum(tt$HA_Event_Obs[tt$Vaccinated == 0] %in% 1)), check.names = FALSE))
s14d <- dplyr::bind_rows(base::lapply(base::names(out_lab), function(y) eff_row("Pooled nested trials", out_lab[y], est_eff(tt, y, "Vaccinated", "sw", "factor(Trial)", cluster = TRUE))))
save_docx(base::list("Panel A. Robustness of the single-trial estimates (time zero at Wave 10)" = s14a, "Panel B. Negative-control analyses" = s14b, "Panel C. Design of the nested trials" = s14c, "Panel D. Pooled estimates from the nested trials" = s14d), "Supplementary Table S14. Robustness analyses, negative controls and nested trials for the target trial emulation of herpes zoster vaccination", base::file.path(output_dir, "Table S14.docx"), landscape = TRUE)
# Console output of the main results.
base::print(t2b, row.names = FALSE)
base::print(s14a, row.names = FALSE)
base::print(s14b, row.names = FALSE)
base::print(s14c, row.names = FALSE)
base::print(s14d, row.names = FALSE)
base::cat("\nPart 4 completed: Figure 4.pdf/png/tif/xlsx, Table 2.docx, Table S13-S14.docx\n")
