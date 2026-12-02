# Part 3: mediation analysis (Figure 3 and Supplementary Tables S11-S12).
# Parametric g-computation of marginal natural effects for 12 single mediators with 1,000 bootstrap resamples and Benjamini-Hochberg FDR correction,
# and interventional effects for joint mediation by general pain severity, depressive symptoms and fatigue (Vansteelandt and Daniel, 2017).
base::rm(list = base::ls())
library(dplyr)
library(forestploter)
library(grid)
library(openxlsx)
library(flextable)
library(officer)
output_dir <- "."
base::load(base::file.path(output_dir, "HRS_analysis_data.RData"))
# Helper functions for formatting, Word output and mediational E-values.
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
evalue <- function(rr) {
  rr <- base::ifelse(rr < 1, 1 / rr, rr)
  rr + base::sqrt(rr * (rr - 1))
}
evalue_ci <- function(l, u) base::ifelse(l > 1, evalue(l), base::ifelse(u < 1, evalue(u), 1))
odds <- function(p) p / (1 - p)
ci95 <- function(x) stats::quantile(x, c(0.025, 0.975), na.rm = TRUE)
# Analysis variables: exposure (herpes zoster history in 2008), mediators (2012; biomarkers 2010 or 2012) and outcome (persistent headache in 2016).
dm <- HRS_Analysis %>% dplyr::mutate(A = Shingles_9, Y = Headache_13, Y1 = Headache_9, logCRP_Base = base::log(base::pmax(CRP_Base, 0.01)), logCRP_Med = base::log(base::pmax(CRP_Med, 0.01)), Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
cv <- base::paste(covs, collapse = " + ")
med_spec <- base::data.frame(var = c("CESD_8_11", "Fatigue_11", "Pain_Severity_11", "Pain_Interference_11", "Back_Pain_11", "Dizziness_11", "Sleep_Medication_11", "Sleep_Rested_11", "ADL_Score_11", "Cognition_27_11", "logCRP_Med", "Cystatin_Med"), base = c("CESD_8", "Fatigue", "Pain_Severity", "Pain_Interference", "Back_Pain", "Dizziness", "Sleep_Medication", "Sleep_Rested", "ADL_Score", "Cognition_27", "logCRP_Base", "Cystatin_Base"), type = c("linear", "logistic", "linear", "logistic", "logistic", "logistic", "logistic", "linear", "linear", "linear", "linear", "linear"), label = c("Depressive symptoms (CESD-8)", "Fatigue", "General pain severity", "Pain limits usual activities", "Back pain", "Dizziness", "Sleep medication use", "Not feeling rested on waking", "ADL difficulties", "Cognition score", "C-reactive protein (log)", "Cystatin C"), wave = c(base::rep("2012", 10), "2010 or 2012", "2010 or 2012"), stringsAsFactors = FALSE)
covs_for <- function(mb) base::setdiff(covs, mb)
n_boot <- 1000
base::set.seed(20261202)
# Single-mediator g-computation (natural direct and indirect effects on the odds ratio scale) with percentile bootstrap confidence intervals.
gcomp_single <- function(dat, m, mb, type) {
  cvm <- base::paste(covs_for(mb), collapse = " + ")
  fm <- stats::as.formula(base::paste(m, "~ A + Y1 +", mb, "+", cvm))
  fy <- stats::as.formula(base::paste("Y ~ A *", m, "+ Y1 +", mb, "+", cvm))
  mm <- if(type == "linear") stats::lm(fm, data = dat) else stats::glm(fm, data = dat, family = stats::binomial())
  my <- stats::glm(fy, data = dat, family = stats::binomial())
  draw_m <- function(a) {
    nd <- dat
    nd$A <- a
    mu <- stats::predict(mm, newdata = nd, type = "response")
    if(type == "linear") mu + stats::rnorm(base::nrow(nd), 0, stats::sigma(mm)) else stats::rbinom(base::nrow(nd), 1, mu)
  }
  py <- function(a, mv) {
    nd <- dat
    nd$A <- a
    nd[[m]] <- mv
    base::mean(stats::predict(my, newdata = nd, type = "response"))
  }
  m0 <- draw_m(0)
  m1 <- draw_m(1)
  c(p00 = py(0, m0), p10 = py(1, m0), p11 = py(1, m1), a_coef = base::unname(stats::coef(mm)["A"]), b_coef = base::unname(stats::coef(my)[m]))
}
eff_single <- function(p) c(TE_OR = odds(p[["p11"]]) / odds(p[["p00"]]), NDE_OR = odds(p[["p10"]]) / odds(p[["p00"]]), NIE_OR = odds(p[["p11"]]) / odds(p[["p10"]]), TE_RR = p[["p11"]] / p[["p00"]], NDE_RR = p[["p10"]] / p[["p00"]], NIE_RR = p[["p11"]] / p[["p10"]])
run_single <- function(dat, m, mb, type, B) {
  v <- c("A", "Y", "Y1", m, mb, covs)
  dd <- dat[stats::complete.cases(dat[, v]), v]
  est <- gcomp_single(dd, m, mb, type)
  bs <- base::t(base::replicate(B, gcomp_single(dd[base::sample.int(base::nrow(dd), replace = TRUE), ], m, mb, type)))
  e0 <- eff_single(est)
  eb <- base::t(base::apply(bs, 1, eff_single))
  tr <- if(type == "logistic") base::exp else base::identity
  nie_p <- base::min(1, 2 * base::min((base::sum(eb[, "NIE_OR"] <= 1) + 1) / (B + 1), (base::sum(eb[, "NIE_OR"] >= 1) + 1) / (B + 1)))
  base::data.frame(N = base::nrow(dd), Events = base::sum(dd$Y == 1), a_est = tr(est[["a_coef"]]), a_L = tr(ci95(bs[, "a_coef"])[1]), a_U = tr(ci95(bs[, "a_coef"])[2]), b_est = base::exp(est[["b_coef"]]), b_L = base::exp(ci95(bs[, "b_coef"])[1]), b_U = base::exp(ci95(bs[, "b_coef"])[2]), TE = e0[["TE_OR"]], TE_L = ci95(eb[, "TE_OR"])[1], TE_U = ci95(eb[, "TE_OR"])[2], NDE = e0[["NDE_OR"]], NDE_L = ci95(eb[, "NDE_OR"])[1], NDE_U = ci95(eb[, "NDE_OR"])[2], NIE = e0[["NIE_OR"]], NIE_L = ci95(eb[, "NIE_OR"])[1], NIE_U = ci95(eb[, "NIE_OR"])[2], NIE_P = nie_p, NIE_RR = e0[["NIE_RR"]], NIE_RR_L = ci95(eb[, "NIE_RR"])[1], NIE_RR_U = ci95(eb[, "NIE_RR"])[2], row.names = NULL)
}
res_list <- base::lapply(base::seq_len(base::nrow(med_spec)), function(i) {
  base::cat("Mediator:", med_spec$label[i], "\n")
  base::data.frame(med_spec[i, ], run_single(dm, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot), row.names = NULL)
})
res <- dplyr::bind_rows(res_list) %>% dplyr::mutate(FDR_q = stats::p.adjust(NIE_P, method = "BH"), PM = base::ifelse(FDR_q < 0.05, base::log(NIE) / base::log(TE) * 100, NA_real_), Check_TE = NDE * NIE, E_point = evalue(NIE_RR), E_CI = evalue_ci(NIE_RR_L, NIE_RR_U))
base::print(res %>% dplyr::select(label, N, TE, NDE, NIE, NIE_L, NIE_U, NIE_P, FDR_q, PM, Check_TE), row.names = FALSE)
# Sensitivity analyses for mediators with FDR q < 0.05: self-reported interviews only and exclusion of participants with imputed covariates.
sig_idx <- base::which(res$FDR_q < 0.05)
dm_self <- dm %>% dplyr::filter(!(Proxy_11 %in% c(1, 2)), !(Proxy_13 %in% c(1, 2)))
dm_noimp <- dm %>% dplyr::filter(Imputed_Any == 0)
sens <- dplyr::bind_rows(base::lapply(sig_idx, function(i) {
  base::cat("Sensitivity analysis:", med_spec$label[i], "\n")
  dplyr::bind_rows(base::data.frame(Mediator = med_spec$label[i], Analysis = "Self-reported 2012 and 2016 interviews only", run_single(dm_self, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot)), base::data.frame(Mediator = med_spec$label[i], Analysis = "Excluding participants with imputed covariates", run_single(dm_noimp, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot)))
}))
# Joint mediation by general pain severity, depressive symptoms and fatigue using interventional effects.
jm <- c("Pain_Severity_11", "CESD_8_11", "Fatigue_11")
jb <- base::paste("Y1 + Pain_Severity + CESD_8 + Fatigue +", base::paste(covs_for("CESD_8"), collapse = " + "))
gcomp_joint <- function(dat) {
  s1 <- stats::lm(stats::as.formula(base::paste("Pain_Severity_11 ~ A +", jb)), data = dat)
  s2 <- stats::lm(stats::as.formula(base::paste("CESD_8_11 ~ A + Pain_Severity_11 +", jb)), data = dat)
  s3 <- stats::glm(stats::as.formula(base::paste("Fatigue_11 ~ A + Pain_Severity_11 + CESD_8_11 +", jb)), data = dat, family = stats::binomial())
  g1 <- stats::lm(stats::as.formula(base::paste("Pain_Severity_11 ~ A +", jb)), data = dat)
  g2 <- stats::lm(stats::as.formula(base::paste("CESD_8_11 ~ A +", jb)), data = dat)
  g3 <- stats::glm(stats::as.formula(base::paste("Fatigue_11 ~ A +", jb)), data = dat, family = stats::binomial())
  my <- stats::glm(stats::as.formula(base::paste("Y ~ A * Pain_Severity_11 + A * CESD_8_11 + A * Fatigue_11 +", jb)), data = dat, family = stats::binomial())
  set_a <- function(a) {
    nd <- dat
    nd$A <- a
    nd
  }
  dl <- function(mod, nd) stats::predict(mod, newdata = nd, type = "response") + stats::rnorm(base::nrow(nd), 0, stats::sigma(mod))
  db <- function(mod, nd) stats::rbinom(base::nrow(nd), 1, stats::predict(mod, newdata = nd, type = "response"))
  joint <- function(a) {
    nd <- set_a(a)
    nd$Pain_Severity_11 <- dl(s1, nd)
    nd$CESD_8_11 <- dl(s2, nd)
    nd$Fatigue_11 <- db(s3, nd)
    nd[, jm]
  }
  marg <- function(a) {
    nd <- set_a(a)
    base::data.frame(Pain_Severity_11 = dl(g1, nd), CESD_8_11 = dl(g2, nd), Fatigue_11 = db(g3, nd))
  }
  py <- function(a, mv) {
    nd <- set_a(a)
    nd[, jm] <- mv
    base::mean(stats::predict(my, newdata = nd, type = "response"))
  }
  J0 <- joint(0)
  J1 <- joint(1)
  G0 <- marg(0)
  G1 <- marg(1)
  mix <- function(k) {
    mv <- G0
    mv[[k]] <- G1[[k]]
    mv
  }
  c(pJ00 = py(0, J0), pJ10 = py(1, J0), pJ11 = py(1, J1), pG0 = py(1, G0), pG_pain = py(1, mix("Pain_Severity_11")), pG_cesd = py(1, mix("CESD_8_11")), pG_fat = py(1, mix("Fatigue_11")))
}
eff_joint <- function(p) {
  iie_rd <- p[["pJ11"]] - p[["pJ10"]]
  path_rd <- c(p[["pG_pain"]], p[["pG_cesd"]], p[["pG_fat"]]) - p[["pG0"]]
  te <- p[["pJ11"]] / p[["pJ00"]]
  ide <- p[["pJ10"]] / p[["pJ00"]]
  iie <- p[["pJ11"]] / p[["pJ10"]]
  c(TE_RR = te, IDE_RR = ide, IIE_RR = iie, TE_RD = p[["pJ11"]] - p[["pJ00"]], IDE_RD = p[["pJ10"]] - p[["pJ00"]], IIE_RD = iie_rd, Pain_RD = path_rd[1], CESD_RD = path_rd[2], Fat_RD = path_rd[3], Dep_RD = iie_rd - base::sum(path_rd), Pain_RR = p[["pG_pain"]] / p[["pG0"]], CESD_RR = p[["pG_cesd"]] / p[["pG0"]], Fat_RR = p[["pG_fat"]] / p[["pG0"]], PM_RR = ide * (iie - 1) / (ide * iie - 1) * 100, PM_RD = iie_rd / (p[["pJ11"]] - p[["pJ00"]]) * 100)
}
jv <- c("A", "Y", "Y1", "Pain_Severity", "CESD_8", "Fatigue", jm, covs)
dj <- dm[stats::complete.cases(dm[, jv]), jv]
base::cat("Joint mediation sample size:", base::nrow(dj), "\n")
j_est <- eff_joint(gcomp_joint(dj))
j_boot <- base::t(base::replicate(n_boot, eff_joint(gcomp_joint(dj[base::sample.int(base::nrow(dj), replace = TRUE), ]))))
j_ci <- function(k) ci95(j_boot[, k])
j_p_rr <- function(k) base::min(1, 2 * base::min((base::sum(j_boot[, k] <= 1) + 1) / (n_boot + 1), (base::sum(j_boot[, k] >= 1) + 1) / (n_boot + 1)))
j_p_rd <- function(k) base::min(1, 2 * base::min((base::sum(j_boot[, k] <= 0) + 1) / (n_boot + 1), (base::sum(j_boot[, k] >= 0) + 1) / (n_boot + 1)))
base::print(base::round(j_est, 4))
# Figure 3: forest plot of natural indirect effects for the 12 mediators, and the corresponding data file.
tm_a <- forestploter::forest_theme(base_size = 9, base_family = "Arial", core = list(fg_params = list(hjust = 0, x = 0.01, fontface = "plain"), bg_params = list(fill = c("white", ggplot2::alpha("#F1E4D3", 0.45)))), colhead = list(fg_params = list(hjust = 0, fontface = "bold"), bg_params = list(fill = "#E6D3BC")), refline_gp = grid::gpar(col = "black", lty = "dashed", lwd = 0.8), ci_pch = 18, ci_col = "#333333", ci_fill = "#A83232", ci_lwd = 1.5, footnote_gp = grid::gpar(col = "#636363", fontface = "italic", cex = 0.8), vertline_gp = grid::gpar(col = "#d0d0d0", lty = "solid", lwd = 0.5))
f3 <- res %>% dplyr::arrange(NIE_P)
fp <- base::data.frame(Mediator = f3$label, `Measured` = f3$wave, N = fmt_n(f3$N), ` ` = base::paste(base::rep(" ", 22), collapse = " "), `NIE, OR (95% CI)` = fmt_ci(f3$NIE, f3$NIE_L, f3$NIE_U), `FDR q` = fmt_p(f3$FDR_q), check.names = FALSE)
lo_d <- base::min(f3$NIE_L, 1)
hi_d <- base::max(f3$NIE_U, 1)
step_cand <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5)
k0 <- base::floor((lo_d - 1) / step_cand + 1e-8)
idx <- base::which(1 + step_cand * (k0 + 3) >= hi_d - step_cand / 2)[1]
if(base::is.na(idx)) idx <- base::length(step_cand)
x_step <- step_cand[idx]
k_start <- base::floor((lo_d - 1) / x_step + 1e-8)
x_ticks <- base::round(1 + x_step * (k_start:(k_start + 3)), 2)
x_lo <- base::min(x_ticks[1], lo_d)
x_hi <- base::max(x_ticks[4], hi_d) + x_step * 0.05
p3 <- forestploter::forest(fp, est = f3$NIE, lower = f3$NIE_L, upper = f3$NIE_U, ci_column = 4, ref_line = 1, xlim = c(x_lo, x_hi), ticks_at = x_ticks, ticks_digits = 2, xlab = "Natural indirect effect (odds ratio)", is_summary = base::rep(FALSE, base::nrow(fp)), theme = tm_a)
row_col <- base::ifelse(f3$FDR_q < 0.05, "#A83232", base::ifelse(f3$NIE_P < 0.05, "#C98A2E", "#8C8C8C"))
for(i in base::seq_len(base::nrow(fp))) p3 <- forestploter::edit_plot(p3, row = i, col = 4, which = "ci", gp = grid::gpar(col = row_col[i], fill = row_col[i]))
wh3 <- forestploter::get_wh(plot = p3, unit = "in")
grDevices::cairo_pdf(base::file.path(output_dir, "Figure 3.pdf"), width = wh3[1], height = wh3[2])
base::plot(p3)
grDevices::dev.off()
grDevices::png(base::file.path(output_dir, "Figure 3.png"), width = wh3[1], height = wh3[2], units = "in", res = 300)
base::plot(p3)
grDevices::dev.off()
grDevices::tiff(base::file.path(output_dir, "Figure 3.tif"), width = wh3[1], height = wh3[2], units = "in", res = 300, compression = "lzw")
base::plot(p3)
grDevices::dev.off()
fig3_xlsx <- f3 %>% dplyr::transmute(Mediator = label, Measured = wave, N, Outcome_Events = Events, TE_OR = base::round(TE, 4), NDE_OR = base::round(NDE, 4), NIE_OR = base::round(NIE, 4), NIE_Lower = base::round(NIE_L, 4), NIE_Upper = base::round(NIE_U, 4), NIE_P = base::signif(NIE_P, 4), FDR_q = base::signif(FDR_q, 4), Proportion_Mediated_Pct = base::round(PM, 1), NDE_x_NIE = base::round(Check_TE, 4), Mediational_E_value = base::round(E_point, 2), Mediational_E_value_CI = base::round(E_CI, 2))
openxlsx::write.xlsx(base::list("Figure 3 data" = fig3_xlsx), base::file.path(output_dir, "Figure 3.xlsx"), rowNames = FALSE)
# Supplementary Table S11: single-mediator effect decomposition and sensitivity analyses.
s11a <- f3 %>% dplyr::transmute(Mediator = label, Measured = wave, N = fmt_n(N), `Exposure → mediator, β or OR (95% CI)` = fmt_ci(a_est, a_L, a_U), `Mediator → outcome, OR (95% CI)` = fmt_ci(b_est, b_L, b_U, 2), `Total effect, OR (95% CI)` = fmt_ci(TE, TE_L, TE_U), `NDE, OR (95% CI)` = fmt_ci(NDE, NDE_L, NDE_U), `NIE, OR (95% CI)` = fmt_ci(NIE, NIE_L, NIE_U), `P value (NIE)` = fmt_p(NIE_P), `FDR q` = fmt_p(FDR_q), `Proportion mediated, %` = base::ifelse(base::is.na(PM), "—", base::sprintf("%.1f", PM)), `Mediational E-value (CI)` = base::sprintf("%.2f (%.2f)", E_point, E_CI))
s11b <- if(base::nrow(sens) > 0) sens %>% dplyr::transmute(Mediator, Analysis, N = fmt_n(N), `Total effect, OR (95% CI)` = fmt_ci(TE, TE_L, TE_U), `NIE, OR (95% CI)` = fmt_ci(NIE, NIE_L, NIE_U), `P value (NIE)` = fmt_p(NIE_P)) else base::data.frame(Note = "No mediator reached FDR q < 0.05")
save_docx(base::list("Panel A. Separate mediator models" = s11a, "Panel B. Sensitivity analyses for mediators with FDR q < 0.05" = s11b), "Supplementary Table S11. Single-mediator analyses of the association between herpes zoster history and persistent headache", base::file.path(output_dir, "Table S11.docx"), landscape = TRUE)
# Supplementary Table S12: joint interventional effects, pathway-specific indirect effects, mediator correlations and mediational E-value.
s12a <- base::data.frame(Effect = c("Total effect", "Interventional direct effect", "Joint interventional indirect effect"), `RR (95% CI)` = c(fmt_ci(j_est[["TE_RR"]], j_ci("TE_RR")[1], j_ci("TE_RR")[2]), fmt_ci(j_est[["IDE_RR"]], j_ci("IDE_RR")[1], j_ci("IDE_RR")[2]), fmt_ci(j_est[["IIE_RR"]], j_ci("IIE_RR")[1], j_ci("IIE_RR")[2])), `RD, % (95% CI)` = c(fmt_ci(j_est[["TE_RD"]] * 100, j_ci("TE_RD")[1] * 100, j_ci("TE_RD")[2] * 100, 2), fmt_ci(j_est[["IDE_RD"]] * 100, j_ci("IDE_RD")[1] * 100, j_ci("IDE_RD")[2] * 100, 2), fmt_ci(j_est[["IIE_RD"]] * 100, j_ci("IIE_RD")[1] * 100, j_ci("IIE_RD")[2] * 100, 2)), `P value` = fmt_p(c(j_p_rr("TE_RR"), j_p_rr("IDE_RR"), j_p_rr("IIE_RR"))), check.names = FALSE)
s12a <- dplyr::bind_rows(s12a, base::data.frame(Effect = c("Proportion mediated, RR scale, %", "Proportion mediated, RD scale, %"), `RR (95% CI)` = c(fmt_ci(j_est[["PM_RR"]], j_ci("PM_RR")[1], j_ci("PM_RR")[2], 1), ""), `RD, % (95% CI)` = c("", fmt_ci(j_est[["PM_RD"]], j_ci("PM_RD")[1], j_ci("PM_RD")[2], 1)), `P value` = "", check.names = FALSE))
s12b <- base::data.frame(Pathway = c("Via general pain severity", "Via depressive symptoms (CESD-8)", "Via fatigue", "Via mediator dependence"), `RD, % (95% CI)` = c(fmt_ci(j_est[["Pain_RD"]] * 100, j_ci("Pain_RD")[1] * 100, j_ci("Pain_RD")[2] * 100, 2), fmt_ci(j_est[["CESD_RD"]] * 100, j_ci("CESD_RD")[1] * 100, j_ci("CESD_RD")[2] * 100, 2), fmt_ci(j_est[["Fat_RD"]] * 100, j_ci("Fat_RD")[1] * 100, j_ci("Fat_RD")[2] * 100, 2), fmt_ci(j_est[["Dep_RD"]] * 100, j_ci("Dep_RD")[1] * 100, j_ci("Dep_RD")[2] * 100, 2)), `RR (95% CI)` = c(fmt_ci(j_est[["Pain_RR"]], j_ci("Pain_RR")[1], j_ci("Pain_RR")[2]), fmt_ci(j_est[["CESD_RR"]], j_ci("CESD_RR")[1], j_ci("CESD_RR")[2]), fmt_ci(j_est[["Fat_RR"]], j_ci("Fat_RR")[1], j_ci("Fat_RR")[2]), "—"), `P value` = fmt_p(c(j_p_rd("Pain_RD"), j_p_rd("CESD_RD"), j_p_rd("Fat_RD"), j_p_rd("Dep_RD"))), `Share of joint indirect effect (RD scale), %` = base::sprintf("%.1f", c(j_est[["Pain_RD"]], j_est[["CESD_RD"]], j_est[["Fat_RD"]], j_est[["Dep_RD"]]) / j_est[["IIE_RD"]] * 100), check.names = FALSE)
cm <- stats::cor(dj[, jm])
s12c <- base::data.frame(`Mediator pair` = c("General pain severity and depressive symptoms", "General pain severity and fatigue", "Depressive symptoms and fatigue"), `Pearson r` = base::sprintf("%.2f", c(cm[1, 2], cm[1, 3], cm[2, 3])), check.names = FALSE)
s12d <- base::data.frame(Parameter = c("Mediational E-value, point estimate", "Mediational E-value, confidence limit closest to the null"), Value = base::sprintf("%.2f", c(evalue(j_est[["IIE_RR"]]), evalue_ci(j_ci("IIE_RR")[1], j_ci("IIE_RR")[2]))))
save_docx(base::list("Panel A. Effect decomposition" = s12a, "Panel B. Pathway-specific interventional indirect effects" = s12b, "Panel C. Correlations among 2012 mediators" = s12c, "Panel D. Sensitivity to unmeasured mediator–outcome confounding" = s12d), base::paste0("Supplementary Table S12. Joint mediation by general pain severity, depressive symptoms and fatigue: interventional effects (n = ", fmt_n(base::nrow(dj)), ")"), base::file.path(output_dir, "Table S12.docx"))
# Console output of the main results.
base::print(fig3_xlsx, row.names = FALSE)
base::print(s11b, row.names = FALSE)
base::print(s12a, row.names = FALSE)
base::print(s12b, row.names = FALSE)
base::print(s12c, row.names = FALSE)
base::cat("\nPart 3 completed: Figure 3.pdf/png/tif/xlsx, Table S11-S12.docx\n")
