# 06_mediation_analyses.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Exploratory mediation analyses: interventional effects with persistent headache in 2012 as an exposure-induced mediator-outcome confounder.
# Input: output/data/03_HRS_analysis_dataset.RData; optional data/previous/Figure 3.xlsx (previously reported natural indirect effects shown in Supplementary Table S16)
# Output (output/results): Figure 3, Supplementary Tables S16-S19, Check_mediation_analyses.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages (MASS is called as MASS::polr and not attached, to avoid masking dplyr::select)
library(dplyr)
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
# Mediational E-value (Smith and VanderWeele 2019, from the indirect-effect RR)
evalue <- function(rr) {
  rr <- base::ifelse(rr < 1, 1 / rr, rr)
  rr + base::sqrt(rr * (rr - 1))
}
evalue_ci <- function(l, u) base::ifelse(l > 1, evalue(l), base::ifelse(u < 1, evalue(u), 1))
odds <- function(p) p / (1 - p)
ci95 <- function(x) stats::quantile(x, c(0.025, 0.975), na.rm = TRUE)
# Two-sided bootstrap P value (twice the proportion of bootstrap estimates on the other side of the null, with a +1 correction; failed bootstrap fits are dropped)
boot_p <- function(x, null) {
  x <- x[!base::is.na(x)]
  base::min(1, 2 * base::min((base::sum(x <= null) + 1) / (base::length(x) + 1), (base::sum(x >= null) + 1) / (base::length(x) + 1)))
}
## Analysis data ----
# Exposure: herpes zoster history in 2008; mediators measured in 2012 (biomarkers in 2010 for half-sample A or 2012 for half-sample B); outcome: persistent headache in 2016; L: persistent headache in 2012 (affected by the exposure and a confounder of the 2012 mediators and the 2016 outcome)
dm <- HRS_Analysis %>% dplyr::mutate(A = Shingles_9, Y = Headache_13, Y1 = Headache_9, L = Headache_11, logCRP_Base = base::log(base::pmax(CRP_Base, 0.01)), logCRP_Med = base::log(base::pmax(CRP_Med, 0.01)), Age_10 = Age / 10, BMI_5 = BMI / 5, Race_Black = base::as.integer(Race4 == "Black"), Race_Hispanic = base::as.integer(Race4 == "Hispanic"), Race_Other = base::as.integer(Race4 == "Other"), Edu_Medium = base::as.integer(Education == "Medium"), Edu_High = base::as.integer(Education == "High"))
covs <- c("Age_10", "Female", "Race_Black", "Race_Hispanic", "Race_Other", "Edu_Medium", "Edu_High", "BMI_5", "Smoking_Current", "Drinking", "Diabetes_Mellitus", "Hypertension", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "CESD_8")
# The twelve mediators (type: ordinal = proportional odds model with categorical draws, logistic = binomial draws, resid = linear model with resampled residuals bounded to the observed range; old_type = normal-draw model used for the out-of-range comparison; lo and hi = admissible range of the scale)
med_spec <- base::data.frame(var = c("CESD_8_11", "Fatigue_11", "Pain_Severity_11", "Pain_Interference_11", "Back_Pain_11", "Dizziness_11", "Sleep_Medication_11", "Sleep_Rested_11", "ADL_Score_11", "Cognition_27_11", "logCRP_Med", "Cystatin_Med"), base = c("CESD_8", "Fatigue", "Pain_Severity", "Pain_Interference", "Back_Pain", "Dizziness", "Sleep_Medication", "Sleep_Rested", "ADL_Score", "Cognition_27", "logCRP_Base", "Cystatin_Base"), type = c("ordinal", "logistic", "ordinal", "logistic", "logistic", "logistic", "logistic", "ordinal", "ordinal", "resid", "resid", "resid"), old_type = c("linear", "logistic", "linear", "logistic", "logistic", "logistic", "logistic", "linear", "linear", "linear", "linear", "linear"), lo = c(0, 0, 0, 0, 0, 0, 0, 1, 0, 0, -Inf, 0), hi = c(8, 1, 3, 1, 1, 1, 1, 3, 3, 27, Inf, Inf), label = c("Depressive symptoms (CESD-8)", "Fatigue", "General pain severity", "Pain limits usual activities", "Back pain", "Dizziness", "Sleep medication use", "Not feeling rested on waking", "ADL difficulties", "Cognition score", "C-reactive protein (log)", "Cystatin C"), wave = c(base::rep("2012", 10), "2010 or 2012", "2010 or 2012"), stringsAsFactors = FALSE)
# Covariates (CESD_8 is baseline depressive symptoms and is not added twice for the depressive symptom mediator)
covs_for <- function(mb) base::setdiff(covs, mb)
# Number of bootstrap samples
n_boot <- 1000
base::set.seed(20261202)
## Mediator models and draws within the admissible range ----
# Fit the mediator model (proportional odds with MASS::polr for ordinal, logistic regression for binary, and linear regression for continuous mediators)
fit_med <- function(dat, m, rhs, type) {
  if(type == "logistic") return(stats::glm(stats::as.formula(base::paste(m, "~", rhs)), data = dat, family = stats::binomial()))
  if(type == "ordinal") {
    dat$.Mo <- base::factor(dat[[m]], ordered = TRUE)
    return(MASS::polr(stats::as.formula(base::paste(".Mo ~", rhs)), data = dat, method = "logistic"))
  }
  stats::lm(stats::as.formula(base::paste(m, "~", rhs)), data = dat)
}
# Draw mediator values (ordinal: predicted category probabilities; binary: predicted probability; continuous: predicted mean plus a resampled residual, bounded to the observed range obs)
draw_med <- function(mod, nd, type, obs) {
  if(type == "logistic") return(stats::rbinom(base::nrow(nd), 1, stats::predict(mod, newdata = nd, type = "response")))
  if(type == "ordinal") {
    pr <- stats::predict(mod, newdata = nd, type = "probs")
    if(base::is.null(base::dim(pr))) pr <- base::matrix(pr, nrow = 1, dimnames = base::list(NULL, base::names(pr)))
    cp <- base::t(base::apply(pr, 1, base::cumsum))
    k <- base::pmin(base::rowSums(stats::runif(base::nrow(nd)) > cp) + 1, base::ncol(cp))
    return(base::as.numeric(base::colnames(pr))[k])
  }
  v <- stats::predict(mod, newdata = nd) + base::sample(stats::residuals(mod), base::nrow(nd), replace = TRUE)
  base::pmin(base::pmax(v, base::min(obs)), base::max(obs))
}
# Missing vector returned when a fit fails
na_single <- stats::setNames(base::rep(NA_real_, 5), c("p00", "p10", "p11", "a_coef", "b_coef"))
## Single-mediator interventional effects (Vansteelandt and Daniel 2017; VanderWeele et al. 2014: with an exposure-induced confounder L, mediators are drawn from their distribution under exposure level a* given baseline covariates, and L is integrated over under exposure level a) ----
# use_L = TRUE: main analysis (L included in the outcome model and integrated over); use_L = FALSE: sensitivity analysis without L (same mediator draws)
gcomp_single <- function(dat, m, mb, type, use_L = TRUE) {
  cvm <- base::paste(covs_for(mb), collapse = " + ")
  rhs_m <- base::paste("A + Y1 +", mb, "+", cvm)
  mm <- fit_med(dat, m, rhs_m, type)
  my <- stats::glm(stats::as.formula(base::paste("Y ~ A *", m, base::ifelse(use_L, "+ L", ""), "+ Y1 +", mb, "+", cvm)), data = dat, family = stats::binomial())
  ml <- if(use_L) stats::glm(stats::as.formula(base::paste("L ~", rhs_m)), data = dat, family = stats::binomial()) else NULL
  obs <- dat[[m]]
  draw_m <- function(a) {
    nd <- dat
    nd$A <- a
    draw_med(mm, nd, type, obs)
  }
  # Outcome probability (binary L integrated analytically using P(L = 1 | a, C))
  py <- function(a, mv) {
    nd <- dat
    nd$A <- a
    nd[[m]] <- mv
    if(!use_L) return(base::mean(stats::predict(my, newdata = nd, type = "response")))
    pl <- stats::predict(ml, newdata = nd, type = "response")
    nd$L <- 1
    p1 <- stats::predict(my, newdata = nd, type = "response")
    nd$L <- 0
    p0 <- stats::predict(my, newdata = nd, type = "response")
    base::mean(pl * p1 + (1 - pl) * p0)
  }
  m0 <- draw_m(0)
  m1 <- draw_m(1)
  c(p00 = py(0, m0), p10 = py(1, m0), p11 = py(1, m1), a_coef = base::unname(stats::coef(mm)["A"]), b_coef = base::unname(stats::coef(my)[m]))
}
# Effect decomposition (on the OR scale, overall effect = interventional direct effect x interventional indirect effect)
eff_single <- function(p) c(TE_OR = odds(p[["p11"]]) / odds(p[["p00"]]), IDE_OR = odds(p[["p10"]]) / odds(p[["p00"]]), IIE_OR = odds(p[["p11"]]) / odds(p[["p10"]]), TE_RR = p[["p11"]] / p[["p00"]], IDE_RR = p[["p10"]] / p[["p00"]], IIE_RR = p[["p11"]] / p[["p10"]])
# Single-mediator analysis (point estimate and bootstrap percentile CI; failed bootstrap fits are set to missing and the number of valid samples is reported)
run_single <- function(dat, m, mb, type, B, use_L = TRUE) {
  v <- c("A", "Y", "Y1", if(use_L) "L", m, mb, covs)
  dd <- dat[stats::complete.cases(dat[, v]), v]
  est <- gcomp_single(dd, m, mb, type, use_L)
  bs <- base::t(base::replicate(B, base::tryCatch(gcomp_single(dd[base::sample.int(base::nrow(dd), replace = TRUE), ], m, mb, type, use_L), error = function(e) na_single)))
  e0 <- eff_single(est)
  eb <- base::t(base::apply(bs, 1, eff_single))
  tr <- if(type %in% c("logistic", "ordinal")) base::exp else base::identity
  base::data.frame(N = base::nrow(dd), Events = base::sum(dd$Y == 1), B_valid = base::sum(!base::is.na(eb[, "IIE_OR"])), a_est = tr(est[["a_coef"]]), a_L = tr(ci95(bs[, "a_coef"])[1]), a_U = tr(ci95(bs[, "a_coef"])[2]), b_est = base::exp(est[["b_coef"]]), b_L = base::exp(ci95(bs[, "b_coef"])[1]), b_U = base::exp(ci95(bs[, "b_coef"])[2]), TE = e0[["TE_OR"]], TE_L = ci95(eb[, "TE_OR"])[1], TE_U = ci95(eb[, "TE_OR"])[2], IDE = e0[["IDE_OR"]], IDE_L = ci95(eb[, "IDE_OR"])[1], IDE_U = ci95(eb[, "IDE_OR"])[2], IIE = e0[["IIE_OR"]], IIE_L = ci95(eb[, "IIE_OR"])[1], IIE_U = ci95(eb[, "IIE_OR"])[2], IIE_P = boot_p(eb[, "IIE_OR"], 1), IIE_RR = e0[["IIE_RR"]], IIE_RR_L = ci95(eb[, "IIE_RR"])[1], IIE_RR_U = ci95(eb[, "IIE_RR"])[2], row.names = NULL)
}
# Run the twelve mediators (long running time)
res_list <- base::lapply(base::seq_len(base::nrow(med_spec)), function(i) {
  base::cat("Mediator:", med_spec$label[i], "\n")
  base::data.frame(med_spec[i, ], run_single(dm, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot), row.names = NULL)
})
res <- dplyr::bind_rows(res_list) %>% dplyr::mutate(FDR_q = stats::p.adjust(IIE_P, method = "BH"), PM = base::ifelse(FDR_q < 0.05, base::log(IIE) / base::log(TE) * 100, NA_real_), Check_TE = IDE * IIE, E_point = evalue(IIE_RR), E_CI = evalue_ci(IIE_RR_L, IIE_RR_U))
base::print(res %>% dplyr::select(label, N, B_valid, TE, IDE, IIE, IIE_L, IIE_U, IIE_P, FDR_q, PM, Check_TE), row.names = FALSE)
## Simulated mediator values outside the admissible range: normal draws versus the mediator models used ----
# For mediators previously modelled with linear models, percentage of draws outside the admissible range under normal draws and under the models used, with the exposure set to 0 and to 1
oor_spec <- med_spec %>% dplyr::filter(old_type == "linear")
oor_tab <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(oor_spec)), function(i) {
  m <- oor_spec$var[i]
  mb <- oor_spec$base[i]
  v <- c("A", "Y", "Y1", "L", m, mb, covs)
  dd <- dm[stats::complete.cases(dm[, v]), v]
  rhs <- base::paste("A + Y1 +", mb, "+", base::paste(covs_for(mb), collapse = " + "))
  mo <- stats::lm(stats::as.formula(base::paste(m, "~", rhs)), data = dd)
  mn <- fit_med(dd, m, rhs, oor_spec$type[i])
  dr <- base::lapply(0:1, function(a) {
    nd <- dd
    nd$A <- a
    base::list(old = stats::predict(mo, newdata = nd) + stats::rnorm(base::nrow(nd), 0, stats::sigma(mo)), new = draw_med(mn, nd, oor_spec$type[i], dd[[m]]))
  })
  v_old <- base::unlist(base::lapply(dr, function(z) z$old))
  v_new <- base::unlist(base::lapply(dr, function(z) z$new))
  out_rng <- function(x) base::mean(x < oor_spec$lo[i] | x > oor_spec$hi[i] | (oor_spec$lo[i] == 0 & oor_spec$var[i] == "Cystatin_Med" & x <= 0)) * 100
  base::data.frame(Mediator = oor_spec$label[i], `Admissible range` = base::ifelse(base::is.finite(oor_spec$lo[i]) & base::is.finite(oor_spec$hi[i]), base::sprintf("%g–%g", oor_spec$lo[i], oor_spec$hi[i]), base::ifelse(base::is.finite(oor_spec$lo[i]), base::sprintf(">%g", oor_spec$lo[i]), "Unbounded (log scale)")), `Observed range` = base::sprintf("%.2f–%.2f", base::min(dd[[m]]), base::max(dd[[m]])), `Previous model` = "Linear, normal draws", `Out of range, previous draws, %` = base::sprintf("%.1f", out_rng(v_old)), `Revised model` = dplyr::case_when(oor_spec$type[i] == "ordinal" ~ "Proportional odds, categorical draws", TRUE ~ "Linear, empirical residual draws bounded to observed range"), `Out of range, revised draws, %` = base::sprintf("%.1f", out_rng(v_new)), check.names = FALSE)
}))
base::print(oor_tab, row.names = FALSE)
## Sensitivity analyses for mediators with FDR q < 0.05 (self-reported interviews only, excluding imputed covariates, and without persistent headache in 2012) ----
sig_idx <- base::which(res$FDR_q < 0.05)
dm_self <- dm %>% dplyr::filter(!(Proxy_11 %in% c(1, 2)), !(Proxy_13 %in% c(1, 2)))
dm_noimp <- dm %>% dplyr::filter(Imputed_Any == 0)
sens <- dplyr::bind_rows(base::lapply(sig_idx, function(i) {
  base::cat("Sensitivity analysis:", med_spec$label[i], "\n")
  dplyr::bind_rows(base::data.frame(Mediator = med_spec$label[i], Analysis = "Self-reported 2012 and 2016 interviews only", run_single(dm_self, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot)), base::data.frame(Mediator = med_spec$label[i], Analysis = "Excluding participants with imputed covariates", run_single(dm_noimp, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot)), base::data.frame(Mediator = med_spec$label[i], Analysis = "Not accounting for persistent headache in 2012", run_single(dm, med_spec$var[i], med_spec$base[i], med_spec$type[i], n_boot, use_L = FALSE)))
}))
## Joint mediation by general pain severity, depressive symptoms, and fatigue (interventional effects with persistent headache in 2012 as an exposure-induced confounder; pain and depressive symptoms drawn from proportional odds models) ----
jm <- c("Pain_Severity_11", "CESD_8_11", "Fatigue_11")
jb <- base::paste("Y1 + Pain_Severity + CESD_8 + Fatigue +", base::paste(covs_for("CESD_8"), collapse = " + "))
na_joint <- stats::setNames(base::rep(NA_real_, 7), c("pJ00", "pJ10", "pJ11", "pG0", "pG_pain", "pG_cesd", "pG_fat"))
gcomp_joint <- function(dat) {
  dat$.Po <- base::factor(dat$Pain_Severity_11, ordered = TRUE)
  dat$.Co <- base::factor(dat$CESD_8_11, ordered = TRUE)
  # Joint distribution models (sequential conditional models: pain, then depressive symptoms, then fatigue)
  s1 <- MASS::polr(stats::as.formula(base::paste(".Po ~ A +", jb)), data = dat, method = "logistic")
  s2 <- MASS::polr(stats::as.formula(base::paste(".Co ~ A + Pain_Severity_11 +", jb)), data = dat, method = "logistic")
  s3 <- stats::glm(stats::as.formula(base::paste("Fatigue_11 ~ A + Pain_Severity_11 + CESD_8_11 +", jb)), data = dat, family = stats::binomial())
  # Marginal distribution models (each mediator conditional on exposure and baseline covariates only; the pain model is s1)
  g2 <- MASS::polr(stats::as.formula(base::paste(".Co ~ A +", jb)), data = dat, method = "logistic")
  g3 <- stats::glm(stats::as.formula(base::paste("Fatigue_11 ~ A +", jb)), data = dat, family = stats::binomial())
  # Models for the exposure-induced confounder and the outcome
  ml <- stats::glm(stats::as.formula(base::paste("L ~ A +", jb)), data = dat, family = stats::binomial())
  my <- stats::glm(stats::as.formula(base::paste("Y ~ A * Pain_Severity_11 + A * CESD_8_11 + A * Fatigue_11 + L +", jb)), data = dat, family = stats::binomial())
  set_a <- function(a) {
    nd <- dat
    nd$A <- a
    nd
  }
  db <- function(mod, nd) stats::rbinom(base::nrow(nd), 1, stats::predict(mod, newdata = nd, type = "response"))
  # Draws from the joint distribution (sequential conditional draws that keep the correlation among mediators)
  joint <- function(a) {
    nd <- set_a(a)
    nd$Pain_Severity_11 <- draw_med(s1, nd, "ordinal", NULL)
    nd$CESD_8_11 <- draw_med(s2, nd, "ordinal", NULL)
    nd$Fatigue_11 <- db(s3, nd)
    nd[, jm]
  }
  # Draws from the marginal distributions (independent draws)
  marg <- function(a) {
    nd <- set_a(a)
    base::data.frame(Pain_Severity_11 = draw_med(s1, nd, "ordinal", NULL), CESD_8_11 = draw_med(g2, nd, "ordinal", NULL), Fatigue_11 = db(g3, nd))
  }
  # Outcome probability (L integrated analytically using P(L = 1 | a, C))
  py <- function(a, mv) {
    nd <- set_a(a)
    nd[, jm] <- mv
    pl <- stats::predict(ml, newdata = nd, type = "response")
    nd$L <- 1
    p1 <- stats::predict(my, newdata = nd, type = "response")
    nd$L <- 0
    p0 <- stats::predict(my, newdata = nd, type = "response")
    base::mean(pl * p1 + (1 - pl) * p0)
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
jv <- c("A", "Y", "Y1", "L", "Pain_Severity", "CESD_8", "Fatigue", jm, covs)
dj <- dm[stats::complete.cases(dm[, jv]), jv]
base::cat("Joint mediation sample size:", base::nrow(dj), "\n")
j_est <- eff_joint(gcomp_joint(dj))
j_boot <- base::t(base::replicate(n_boot, eff_joint(base::tryCatch(gcomp_joint(dj[base::sample.int(base::nrow(dj), replace = TRUE), ]), error = function(e) na_joint))))
j_ci <- function(k) ci95(j_boot[, k])
# Two-sided bootstrap P values for joint mediation (null value 1 for RRs and 0 for RDs)
j_p_rr <- function(k) boot_p(j_boot[, k], 1)
j_p_rd <- function(k) boot_p(j_boot[, k], 0)
base::cat("Joint mediation valid bootstrap samples:", base::sum(!base::is.na(j_boot[, "IIE_RR"])), "\n")
base::print(base::round(j_est, 4))
## Figure 3: forest plot of interventional indirect effects of the twelve candidate mediators (exploratory) ----
# Forest plot theme
tm_a <- forestploter::forest_theme(base_size = 9, base_family = "Arial", core = list(fg_params = list(hjust = 0, x = 0.01, fontface = "plain"), bg_params = list(fill = c("white", ggplot2::alpha("#F1E4D3", 0.45)))), colhead = list(fg_params = list(hjust = 0, fontface = "bold"), bg_params = list(fill = "#E6D3BC")), refline_gp = grid::gpar(col = "black", lty = "dashed", lwd = 0.8), ci_pch = 18, ci_col = "#333333", ci_fill = "#A83232", ci_lwd = 1.5, footnote_gp = grid::gpar(col = "#636363", fontface = "italic", cex = 0.8), vertline_gp = grid::gpar(col = "#d0d0d0", lty = "solid", lwd = 0.5))
f3 <- res %>% dplyr::arrange(IIE_P)
fp <- base::data.frame(Mediator = f3$label, `Measured` = f3$wave, N = fmt_n(f3$N), ` ` = base::paste(base::rep(" ", 22), collapse = " "), `IIE, OR (95% CI)` = fmt_ci(f3$IIE, f3$IIE_L, f3$IIE_U), `FDR q` = fmt_p(f3$FDR_q), check.names = FALSE)
# Four axis ticks anchored at 1.00 and covering the data range (ends may extend by up to half an interval)
lo_d <- base::min(f3$IIE_L, 1)
hi_d <- base::max(f3$IIE_U, 1)
step_cand <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5)
k0 <- base::floor((lo_d - 1) / step_cand + 1e-8)
idx <- base::which(1 + step_cand * (k0 + 3) >= hi_d - step_cand / 2)[1]
if(base::is.na(idx)) idx <- base::length(step_cand)
x_step <- step_cand[idx]
k_start <- base::floor((lo_d - 1) / x_step + 1e-8)
x_ticks <- base::round(1 + x_step * (k_start:(k_start + 3)), 2)
x_lo <- base::min(x_ticks[1], lo_d)
x_hi <- base::max(x_ticks[4], hi_d) + x_step * 0.05
p3 <- forestploter::forest(fp, est = f3$IIE, lower = f3$IIE_L, upper = f3$IIE_U, ci_column = 4, ref_line = 1, xlim = c(x_lo, x_hi), ticks_at = x_ticks, ticks_digits = 2, xlab = "Interventional indirect effect (odds ratio)", is_summary = base::rep(FALSE, base::nrow(fp)), theme = tm_a)
# Point colours by significance (red: FDR significant; orange: nominally significant; grey: not significant)
row_col <- base::ifelse(f3$FDR_q < 0.05, "#A83232", base::ifelse(f3$IIE_P < 0.05, "#C98A2E", "#8C8C8C"))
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
# Figure 3 data
fig3_xlsx <- f3 %>% dplyr::transmute(Mediator = label, Measured = wave, Mediator_Model = type, N, Outcome_Events = Events, Valid_Bootstraps = B_valid, TE_OR = base::round(TE, 4), IDE_OR = base::round(IDE, 4), IIE_OR = base::round(IIE, 4), IIE_Lower = base::round(IIE_L, 4), IIE_Upper = base::round(IIE_U, 4), IIE_P = base::signif(IIE_P, 4), FDR_q = base::signif(FDR_q, 4), Proportion_Mediated_Pct = base::round(PM, 1), IDE_x_IIE = base::round(Check_TE, 4), Mediational_E_value = base::round(E_point, 2), Mediational_E_value_CI = base::round(E_CI, 2))
openxlsx::write.xlsx(base::list("Figure 3 data" = fig3_xlsx), base::file.path(output_dir, "Figure 3.xlsx"), rowNames = FALSE)
## Supplementary Tables S16-S18: single-mediator interventional effects, out-of-range draws, and sensitivity analyses ----
tab_s16 <- f3 %>% dplyr::transmute(Mediator = label, Measured = wave, N = fmt_n(N), `Exposure → mediator, β or OR (95% CI)` = fmt_ci(a_est, a_L, a_U), `Mediator → outcome, OR (95% CI)` = fmt_ci(b_est, b_L, b_U, 2), `Overall effect, OR (95% CI)` = fmt_ci(TE, TE_L, TE_U), `IDE, OR (95% CI)` = fmt_ci(IDE, IDE_L, IDE_U), `IIE, OR (95% CI)` = fmt_ci(IIE, IIE_L, IIE_U), `P value (IIE)` = fmt_p(IIE_P), `FDR q` = fmt_p(FDR_q), `Proportion mediated, %` = base::ifelse(base::is.na(PM), "—", base::sprintf("%.1f", PM)), `Mediational E-value (CI)` = base::sprintf("%.2f (%.2f)", E_point, E_CI))
tab_s18 <- if(base::nrow(sens) > 0) sens %>% dplyr::transmute(Mediator, Analysis, N = fmt_n(N), `Overall effect, OR (95% CI)` = fmt_ci(TE, TE_L, TE_U), `IIE, OR (95% CI)` = fmt_ci(IIE, IIE_L, IIE_U), `P value (IIE)` = fmt_p(IIE_P)) else base::data.frame(Note = "No mediator reached FDR q < 0.05")
# Previously reported natural indirect effects for Supplementary Table S16 (read from previous_dir; skipped if the file is absent)
previous_dir <- base::file.path("data", "previous")
old_f3_path <- base::file.path(previous_dir, "Figure 3.xlsx")
tab_s16_prev <- if(base::file.exists(old_f3_path)) openxlsx::read.xlsx(old_f3_path) %>% dplyr::transmute(Mediator, `Previous: NIE, OR (95% CI)` = fmt_ci(NIE_OR, NIE_Lower, NIE_Upper), `Previous: FDR q` = fmt_p(FDR_q)) %>% dplyr::left_join(f3 %>% dplyr::transmute(Mediator = label, `Revised: IIE, OR (95% CI)` = fmt_ci(IIE, IIE_L, IIE_U), `Revised: FDR q` = fmt_p(FDR_q)), by = "Mediator") else base::data.frame(Note = "Previous Figure 3 data not found")
save_docx(base::list("Interventional effects accounting for persistent headache in 2012" = tab_s16, "Previously reported natural indirect effects" = tab_s16_prev), "Supplementary Table S16. Exploratory single-mediator analyses of the association between herpes zoster history and persistent headache", base::file.path(output_dir, "Table S16.docx"), landscape = TRUE)
save_docx(base::list(oor_tab), "Supplementary Table S17. Simulated mediator values outside the admissible range under normal draws from linear models and under the mediator models used in the analyses", base::file.path(output_dir, "Table S17.docx"), landscape = TRUE)
save_docx(base::list(tab_s18), "Supplementary Table S18. Sensitivity analyses for mediators with false discovery rate q values below 0.05", base::file.path(output_dir, "Table S18.docx"))
## Supplementary Table S19: joint mediation by general pain severity, depressive symptoms, and fatigue ----
tab_s19_effects <- base::data.frame(Effect = c("Overall effect", "Interventional direct effect", "Joint interventional indirect effect"), `RR (95% CI)` = c(fmt_ci(j_est[["TE_RR"]], j_ci("TE_RR")[1], j_ci("TE_RR")[2]), fmt_ci(j_est[["IDE_RR"]], j_ci("IDE_RR")[1], j_ci("IDE_RR")[2]), fmt_ci(j_est[["IIE_RR"]], j_ci("IIE_RR")[1], j_ci("IIE_RR")[2])), `RD, % (95% CI)` = c(fmt_ci(j_est[["TE_RD"]] * 100, j_ci("TE_RD")[1] * 100, j_ci("TE_RD")[2] * 100, 2), fmt_ci(j_est[["IDE_RD"]] * 100, j_ci("IDE_RD")[1] * 100, j_ci("IDE_RD")[2] * 100, 2), fmt_ci(j_est[["IIE_RD"]] * 100, j_ci("IIE_RD")[1] * 100, j_ci("IIE_RD")[2] * 100, 2)), `P value` = fmt_p(c(j_p_rr("TE_RR"), j_p_rr("IDE_RR"), j_p_rr("IIE_RR"))), check.names = FALSE)
tab_s19_effects <- dplyr::bind_rows(tab_s19_effects, base::data.frame(Effect = c("Proportion mediated, RR scale, %", "Proportion mediated, RD scale, %"), `RR (95% CI)` = c(fmt_ci(j_est[["PM_RR"]], j_ci("PM_RR")[1], j_ci("PM_RR")[2], 1), ""), `RD, % (95% CI)` = c("", fmt_ci(j_est[["PM_RD"]], j_ci("PM_RD")[1], j_ci("PM_RD")[2], 1)), `P value` = "", check.names = FALSE))
tab_s19_paths <- base::data.frame(Pathway = c("Via general pain severity", "Via depressive symptoms (CESD-8)", "Via fatigue", "Via mediator dependence"), `RD, % (95% CI)` = c(fmt_ci(j_est[["Pain_RD"]] * 100, j_ci("Pain_RD")[1] * 100, j_ci("Pain_RD")[2] * 100, 2), fmt_ci(j_est[["CESD_RD"]] * 100, j_ci("CESD_RD")[1] * 100, j_ci("CESD_RD")[2] * 100, 2), fmt_ci(j_est[["Fat_RD"]] * 100, j_ci("Fat_RD")[1] * 100, j_ci("Fat_RD")[2] * 100, 2), fmt_ci(j_est[["Dep_RD"]] * 100, j_ci("Dep_RD")[1] * 100, j_ci("Dep_RD")[2] * 100, 2)), `RR (95% CI)` = c(fmt_ci(j_est[["Pain_RR"]], j_ci("Pain_RR")[1], j_ci("Pain_RR")[2]), fmt_ci(j_est[["CESD_RR"]], j_ci("CESD_RR")[1], j_ci("CESD_RR")[2]), fmt_ci(j_est[["Fat_RR"]], j_ci("Fat_RR")[1], j_ci("Fat_RR")[2]), "—"), `P value` = fmt_p(c(j_p_rd("Pain_RD"), j_p_rd("CESD_RD"), j_p_rd("Fat_RD"), j_p_rd("Dep_RD"))), `Share of joint indirect effect (RD scale), %` = base::sprintf("%.1f", c(j_est[["Pain_RD"]], j_est[["CESD_RD"]], j_est[["Fat_RD"]], j_est[["Dep_RD"]]) / j_est[["IIE_RD"]] * 100), check.names = FALSE)
cm <- stats::cor(dj[, jm])
tab_s19_cor <- base::data.frame(`Mediator pair` = c("General pain severity and depressive symptoms", "General pain severity and fatigue", "Depressive symptoms and fatigue"), `Pearson r` = base::sprintf("%.2f", c(cm[1, 2], cm[1, 3], cm[2, 3])), check.names = FALSE)
tab_s19_evalue <- base::data.frame(Parameter = c("Mediational E-value, point estimate", "Mediational E-value, confidence limit closest to the null"), Value = base::sprintf("%.2f", c(evalue(j_est[["IIE_RR"]]), evalue_ci(j_ci("IIE_RR")[1], j_ci("IIE_RR")[2]))))
save_docx(base::list("Effect decomposition" = tab_s19_effects, "Pathway-specific interventional indirect effects (exploratory)" = tab_s19_paths, "Correlations among 2012 mediators" = tab_s19_cor, "Sensitivity to unmeasured mediator-outcome confounding" = tab_s19_evalue), base::paste0("Supplementary Table S19. Joint interventional effects of general pain severity, depressive symptoms, and fatigue accounting for persistent headache in 2012 (n = ", fmt_n(base::nrow(dj)), ")"), base::file.path(output_dir, "Table S19.docx"))
## Check file for the mediation analyses ----
openxlsx::write.xlsx(base::list("Single-mediator effects" = fig3_xlsx, "Out-of-range draws" = oor_tab, "Comparison with NIE" = tab_s16_prev, "Sensitivity analyses" = tab_s18, "Joint mediation" = tab_s19_effects, "Joint mediation pathways" = tab_s19_paths), base::file.path(output_dir, "Check_mediation_analyses.xlsx"), rowNames = FALSE)
## Console checks ----
base::print(fig3_xlsx, row.names = FALSE)
base::print(tab_s18, row.names = FALSE)
base::print(tab_s16_prev, row.names = FALSE)
base::print(tab_s19_effects, row.names = FALSE)
base::print(tab_s19_paths, row.names = FALSE)
base::print(tab_s19_cor, row.names = FALSE)
base::cat("\nDone: Figure 3.pdf/png/tif/xlsx, Table S16-S19.docx, Check_mediation_analyses.xlsx\n")
