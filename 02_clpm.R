# =============================================================================
# 02  Bidirectional association between shingles and headache:
#     cross-lagged panel models over three waves
#
# Primary model
#   * Three-wave CLPM with binary indicators declared as ordered and estimated
#     with WLSMV (probit link, theta parameterisation; the delta
#     parameterisation is unstable when ordered variables act as both
#     outcomes and predictors). Treating 0/1 outcomes
#     as continuous under ML/MLR yields a misspecified linear probability model.
#   * All six disease indicators are endogenous (t1 indicators regressed on the
#     baseline covariates), so every lagged path is on the latent-response scale.
#   * Direction of dominance is tested formally: differences between fully
#     standardized cross-lagged coefficients with delta-method SEs, instead of
#     an ad hoc ratio of point estimates (undefined when signs differ).
#   * Time invariance of autoregressive and cross-lagged paths is tested with a
#     scaled chi-square difference test.
#
# Sensitivity model
#   * Random-intercept CLPM (Hamaker et al., Psychol Methods 2015), separating
#     stable between-person differences from within-person carry-over effects.
#     Estimated as a linear model with robust ML because the categorical
#     RI-CLPM is weakly identified with three binary waves.
# =============================================================================

source("config.R")
source(file.path("R", "utils.R"))
suppressPackageStartupMessages(library(lavaan))

log_header("02  Cross-lagged panel models: shingles <-> headache")

dat <- load_analysis_data()
w   <- CONFIG$waves
covs <- CONFIG$clpm_covariates

# ---- Analytic sample ---------------------------------------------------------------
t1 <- wave_slice(dat, w[["t1"]], c("Shingles", "Headache", covs), "t1")
names(t1) <- sub("_t1$", "", names(t1))
names(t1)[names(t1) %in% c("Shingles", "Headache")] <- c("Shingles_t1", "Headache_t1")
t2 <- wave_slice(dat, w[["t2"]], c("Shingles", "Headache"), "t2")
t3 <- wave_slice(dat, w[["t3"]], c("Shingles", "Headache"), "t3")

panel_all <- t1 %>% left_join(t2, by = "ID") %>% left_join(t3, by = "ID")
dis_vars  <- c("Shingles_t1", "Headache_t1", "Shingles_t2", "Headache_t2",
               "Shingles_t3", "Headache_t3")
panel_all$Analytic <- stats::complete.cases(panel_all[, c(dis_vars, covs)])
clpm <- panel_all[panel_all$Analytic, ]

flow <- data.frame(
  Step = c("Participants at baseline wave",
           "With disease status at all three waves",
           "With complete baseline covariates (analytic sample)"),
  N = c(nrow(panel_all),
        sum(stats::complete.cases(panel_all[, dis_vars])),
        nrow(clpm))
)
print(flow)

# Attrition: analytic vs excluded baseline participants
attr_vars <- c("Shingles_t1", "Headache_t1", covs)
attrition <- data.frame(
  Variable = attr_vars,
  Analytic_Mean = vapply(attr_vars, function(v) mean(panel_all[[v]][panel_all$Analytic], na.rm = TRUE), numeric(1)),
  Excluded_Mean = vapply(attr_vars, function(v) mean(panel_all[[v]][!panel_all$Analytic], na.rm = TRUE), numeric(1)),
  SMD = vapply(attr_vars, function(v) weighted_smd(panel_all[[v]], as.numeric(panel_all$Analytic)), numeric(1))
)

# ---- Descriptives --------------------------------------------------------------------
prevalence <- data.frame(
  Wave = paste("Wave", w),
  Shingles_n   = colSums(clpm[, c("Shingles_t1", "Shingles_t2", "Shingles_t3")]),
  Shingles_pct = 100 * colMeans(clpm[, c("Shingles_t1", "Shingles_t2", "Shingles_t3")]),
  Headache_n   = colSums(clpm[, c("Headache_t1", "Headache_t2", "Headache_t3")]),
  Headache_pct = 100 * colMeans(clpm[, c("Headache_t1", "Headache_t2", "Headache_t3")]),
  row.names = NULL
)

transitions <- data.frame(
  Interval = rep(c(sprintf("Wave %s-%s", w[1], w[2]), sprintf("Wave %s-%s", w[2], w[3])), each = 2),
  Condition = rep(c("Shingles", "Headache"), 2),
  At_risk = c(sum(clpm$Shingles_t1 == 0), sum(clpm$Headache_t1 == 0),
              sum(clpm$Shingles_t2 == 0), sum(clpm$Headache_t2 == 0)),
  Incident = c(sum(clpm$Shingles_t1 == 0 & clpm$Shingles_t2 == 1),
               sum(clpm$Headache_t1 == 0 & clpm$Headache_t2 == 1),
               sum(clpm$Shingles_t2 == 0 & clpm$Shingles_t3 == 1),
               sum(clpm$Headache_t2 == 0 & clpm$Headache_t3 == 1))
)
transitions$Incidence_pct <- 100 * transitions$Incident / transitions$At_risk

tetra <- lavCor(clpm[, dis_vars], ordered = dis_vars)

# Centre/scale continuous covariates for numerical stability
for (v in intersect(c("Age", "BMI"), covs)) clpm[[v]] <- as.numeric(scale(clpm[[v]]))

# ---- Primary CLPM (WLSMV, probit) ---------------------------------------------------
cov_rhs <- paste(covs, collapse = " + ")

clpm_model <- paste0('
  Shingles_t1 ~ ', cov_rhs, '
  Headache_t1 ~ ', cov_rhs, '

  Shingles_t2 ~ a1*Shingles_t1 + b1*Headache_t1 + ', cov_rhs, '
  Headache_t2 ~ a2*Headache_t1 + b2*Shingles_t1 + ', cov_rhs, '
  Shingles_t3 ~ a3*Shingles_t2 + b3*Headache_t2 + ', cov_rhs, '
  Headache_t3 ~ a4*Headache_t2 + b4*Shingles_t2 + ', cov_rhs, '

  Shingles_t1 ~~ Headache_t1
  Shingles_t2 ~~ Headache_t2
  Shingles_t3 ~~ Headache_t3

  SH_avg   := (b2 + b4) / 2
  HS_avg   := (b1 + b3) / 2
  diff_t12 := b2 - b1
  diff_t23 := b4 - b3
  diff_avg := SH_avg - HS_avg
')

fit <- sem(clpm_model, data = clpm, ordered = dis_vars,
           estimator = "WLSMV", parameterization = "theta")
if (!lavInspect(fit, "converged")) warning("Primary CLPM did not converge.")

pe <- parameterEstimates(fit, ci = TRUE)
ss <- standardizedSolution(fit, type = "std.all", ci = TRUE)
key <- merge(pe[pe$label != "", c("lhs", "op", "rhs", "label", "est", "se", "z", "pvalue", "ci.lower", "ci.upper")],
             ss[, c("lhs", "op", "rhs", "est.std", "ci.lower", "ci.upper")],
             by = c("lhs", "op", "rhs"), suffixes = c("", ".std"))

path_info <- data.frame(
  label = c("b2", "b1", "a1", "a2", "b4", "b3", "a3", "a4"),
  Interval = rep(c(sprintf("Wave %s-%s", w[1], w[2]), sprintf("Wave %s-%s", w[2], w[3])), each = 4),
  Path = rep(c("Shingles -> Headache", "Headache -> Shingles",
               "Shingles autoregression", "Headache autoregression"), 2)
)
main_paths <- merge(path_info, key, by = "label", sort = FALSE)
main_paths <- main_paths[match(path_info$label, main_paths$label), ]
main_paths <- data.frame(
  Interval = main_paths$Interval, Path = main_paths$Path,
  B = main_paths$est, SE = main_paths$se,
  `B (95% CI)` = format_ci(main_paths$est, main_paths$ci.lower, main_paths$ci.upper),
  `Std beta (95% CI)` = format_ci(main_paths$est.std, main_paths$ci.lower.std, main_paths$ci.upper.std),
  P = main_paths$pvalue, `P value` = format_p(main_paths$pvalue),
  check.names = FALSE
)
print(main_paths[, c("Interval", "Path", "B (95% CI)", "P value")], row.names = FALSE)

def <- ss[ss$op == ":=", ]
names(def)[names(def) == "est.std"] <- "est"
direction_tests <- data.frame(
  Contrast = c("Average Shingles -> Headache", "Average Headache -> Shingles",
               sprintf("Difference (S->H minus H->S), wave %s-%s", w[1], w[2]),
               sprintf("Difference (S->H minus H->S), wave %s-%s", w[2], w[3]),
               "Difference of averages"),
  Estimate = def$est, SE = def$se,
  `95% CI` = sprintf("%.3f, %.3f", def$ci.lower, def$ci.upper),
  P = def$pvalue, `P value` = format_p(def$pvalue),
  check.names = FALSE
)
print(direction_tests[, c("Contrast", "Estimate", "95% CI", "P value")], row.names = FALSE)

# ---- Time invariance -----------------------------------------------------------------------
fit_inv <- sem(paste0(clpm_model, '\n a1 == a3 \n a2 == a4 \n b1 == b3 \n b2 == b4'),
               data = clpm, ordered = dis_vars, estimator = "WLSMV", parameterization = "theta")
inv_test <- tryCatch({
  lrt <- lavTestLRT(fit, fit_inv)
  data.frame(Model = c("Free paths", "Time-invariant paths"),
             Df = lrt$Df, Chisq = lrt$Chisq,
             `Delta chisq (scaled)` = lrt$`Chisq diff`, `Delta df` = lrt$`Df diff`,
             P = lrt$`Pr(>Chisq)`, check.names = FALSE)
}, error = function(e) data.frame(Note = paste("Difference test failed:", conditionMessage(e))))

fit_idx <- c("chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "tli.scaled",
             "rmsea.scaled", "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled", "srmr")
fit_tab <- if (lavInspect(fit, "converged")) {
  data.frame(Index = fit_idx, Value = round(unname(fitMeasures(fit, fit_idx)), 4))
} else data.frame(Note = "Model did not converge")

covariate_effects <- pe[pe$op == "~" & pe$rhs %in% covs,
                        c("lhs", "rhs", "est", "se", "pvalue", "ci.lower", "ci.upper")]

# ---- Sensitivity: RI-CLPM ----------------------------------------------------------------
riclpm_model <- paste0('
  RI_S =~ 1*Shingles_t1 + 1*Shingles_t2 + 1*Shingles_t3
  RI_H =~ 1*Headache_t1 + 1*Headache_t2 + 1*Headache_t3

  wS1 =~ 1*Shingles_t1
  wS2 =~ 1*Shingles_t2
  wS3 =~ 1*Shingles_t3
  wH1 =~ 1*Headache_t1
  wH2 =~ 1*Headache_t2
  wH3 =~ 1*Headache_t3

  Shingles_t1 ~~ 0*Shingles_t1
  Shingles_t2 ~~ 0*Shingles_t2
  Shingles_t3 ~~ 0*Shingles_t3
  Headache_t1 ~~ 0*Headache_t1
  Headache_t2 ~~ 0*Headache_t2
  Headache_t3 ~~ 0*Headache_t3

  wS2 ~ a1*wS1 + b1*wH1
  wH2 ~ a2*wH1 + b2*wS1
  wS3 ~ a3*wS2 + b3*wH2
  wH3 ~ a4*wH2 + b4*wS2

  wS1 ~~ wH1
  wS2 ~~ wH2
  wS3 ~~ wH3

  RI_S ~~ RI_S
  RI_H ~~ RI_H
  RI_S ~~ RI_H
  RI_S ~~ 0*wS1 + 0*wH1
  RI_H ~~ 0*wS1 + 0*wH1

  Shingles_t1 + Shingles_t2 + Shingles_t3 + Headache_t1 + Headache_t2 + Headache_t3 ~ ', cov_rhs, '

  diff_avg := (b2 + b4) / 2 - (b1 + b3) / 2
')

ri_out <- tryCatch({
  fit_ri <- sem(riclpm_model, data = clpm, estimator = "MLR", meanstructure = TRUE)
  admissible <- suppressWarnings(lavInspect(fit_ri, "post.check"))
  ss_ri <- standardizedSolution(fit_ri, type = "std.all", ci = TRUE)
  pe_ri <- parameterEstimates(fit_ri, ci = TRUE)
  lab <- c("b2", "b1", "a1", "a2", "b4", "b3", "a3", "a4", "diff_avg")
  ri_pe <- pe_ri[match(lab, pe_ri$label), ]
  ri_ss <- ss_ri[match(lab, pe_ri$label[match(paste(ss_ri$lhs, ss_ri$op, ss_ri$rhs),
                                              paste(pe_ri$lhs, pe_ri$op, pe_ri$rhs))]), ]
  list(
    paths = data.frame(
      Path = c(path_info$Path, "Difference of average cross-lagged effects"),
      Interval = c(path_info$Interval, "Both"),
      B = ri_pe$est, SE = ri_pe$se, P = ri_pe$pvalue,
      `B (95% CI)` = format_ci(ri_pe$est, ri_pe$ci.lower, ri_pe$ci.upper),
      `Std beta` = ri_ss$est.std,
      check.names = FALSE),
    fit = data.frame(
      Index = c("chisq.scaled", "df", "cfi.robust", "tli.robust", "rmsea.robust", "srmr",
                "admissible_solution"),
      Value = c(round(unname(fitMeasures(fit_ri, c("chisq.scaled", "df", "cfi.robust",
                                                   "tli.robust", "rmsea.robust", "srmr"))), 4),
                as.numeric(isTRUE(admissible))))
  )
}, error = function(e) {
  warning("RI-CLPM failed: ", conditionMessage(e))
  list(paths = data.frame(Note = conditionMessage(e)), fit = NULL)
})

# ---- Output ----------------------------------------------------------------------------
save_workbook(list(
  Sample_Flow = flow, Attrition = attrition, Prevalence = prevalence,
  Incidence = transitions, Tetrachoric_Corr = data.frame(Variable = rownames(tetra), round(tetra, 3)),
  CLPM_Paths = main_paths, Direction_Tests = direction_tests,
  Time_Invariance = inv_test, CLPM_Fit = fit_tab, Covariate_Effects = covariate_effects,
  RICLPM_Paths = ri_out$paths, RICLPM_Fit = ri_out$fit
), out_path("tables", "Table2_CLPM.xlsx"))

save_docx_tables(list(
  list(title = "Table 2. Cross-lagged panel model of shingles and headache",
       data = main_paths[, c("Interval", "Path", "B (95% CI)", "Std beta (95% CI)", "P value")],
       note = paste("Probit coefficients from a WLSMV-estimated cross-lagged panel model adjusted for",
                    paste(label_of(covs), collapse = ", "),
                    sprintf(". Analytic sample n = %d. Std beta, fully standardized coefficient.", nrow(clpm)))),
  list(title = "Table S1. Tests of the direction of cross-lagged effects",
       data = direction_tests[, c("Contrast", "Estimate", "95% CI", "P value")],
       note = "Contrasts of fully standardized cross-lagged coefficients; SEs by the delta method.")
), out_path("tables", "Table2_CLPM.docx"))

save_session_info("02_clpm")
