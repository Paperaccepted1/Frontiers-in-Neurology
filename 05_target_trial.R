# =============================================================================
# 05  Emulated target trial: shingles vaccination and incident shingles,
#     headache, and the sequence shingles -> headache
#
# Protocol summary
#   Eligibility   free of shingles and headache at the baseline wave (t1),
#                 complete baseline confounders
#   Strategies    vaccinated by t1 vs not vaccinated by t1
#   Time zero     t1 interview (treatment fixed at time zero, so no
#                 immortal time; a later vaccination cannot be counted as
#                 baseline exposure)
#   Outcomes      incident shingles at t2 or t3; incident headache at t2 or t3;
#                 sequential outcome = shingles at t2 followed by headache at t3
#   Censoring     missing outcome waves (attrition, death); handled by inverse
#                 probability of censoring weights / AIPW
#   Estimands     risk under each strategy, risk difference, risk ratio,
#                 vaccine effectiveness VE = 1 - RR
#   Estimators    IPW (stabilised, truncated), parametric g-formula, and AIPW
#                 (primary; doubly robust). 95% CIs from a non-parametric
#                 bootstrap that re-estimates all nuisance models.
#
# Additional analyses
#   * Covariate balance with correctly weighted SMDs; PS overlap and Love plots
#   * Subgroups: IPW-weighted risk ratios (robust SE) with interaction tests
#   * New-user sequential design: among participants unvaccinated at t1,
#     vaccination reported at t2 vs not, outcomes at t3, t1 confounders
#   * Untruncated weights; optional negative-control outcome
#   * E-values for the point estimate and the CI limit closest to the null
# =============================================================================

source("config.R")
source(file.path("R", "utils.R"))
source(file.path("R", "tte_fun.R"))
suppressPackageStartupMessages({ library(survey); library(ggplot2) })

log_header("05  Target trial emulation: shingles vaccination")

tcfg <- CONFIG$tte
covs <- CONFIG$tte_covariates
w    <- CONFIG$waves
tte_files <- c("config.R", file.path("R", "utils.R"), file.path("R", "tte_fun.R"))

dat <- load_analysis_data()
covs <- intersect(covs, names(dat))

base_vars <- unique(c("Shingles", "Headache", "Shingles_Vaccine", covs))
t1 <- wave_slice(dat, w[["t1"]], base_vars, "t1")
names(t1) <- sub("_t1$", "", names(t1))
names(t1)[names(t1) %in% c("Shingles", "Headache", "Shingles_Vaccine")] <-
  c("Shingles_t1", "Headache_t1", "Vaccine_t1")[match(names(t1)[names(t1) %in% c("Shingles", "Headache", "Shingles_Vaccine")],
                                                      c("Shingles", "Headache", "Shingles_Vaccine"))]
t2 <- wave_slice(dat, w[["t2"]], c("Shingles", "Headache", "Shingles_Vaccine"), "t2")
t3 <- wave_slice(dat, w[["t3"]], c("Shingles", "Headache"), "t3")
names(t2)[names(t2) == "Shingles_Vaccine_t2"] <- "Vaccine_t2"
cohort_all <- t1 %>% left_join(t2, by = "ID") %>% left_join(t3, by = "ID")

#' Incident outcome over two follow-up waves: 1 if any observed event,
#' 0 only if both waves observed without event, NA (censored) otherwise
incident_any <- function(a, b) {
  ifelse((!is.na(a) & a == 1) | (!is.na(b) & b == 1), 1,
         ifelse(!is.na(a) & !is.na(b), 0, NA))
}

# ---- Primary cohort --------------------------------------------------------------------
flow <- data.frame(Step = "Participants at baseline wave", N = nrow(cohort_all))
coh <- cohort_all[!is.na(cohort_all$Shingles_t1) & !is.na(cohort_all$Headache_t1) &
                    cohort_all$Shingles_t1 == 0 & cohort_all$Headache_t1 == 0, ]
flow <- rbind(flow, data.frame(Step = "Free of shingles and headache at baseline", N = nrow(coh)))
coh <- coh[!is.na(coh$Vaccine_t1), ]
flow <- rbind(flow, data.frame(Step = "Known vaccination status at baseline", N = nrow(coh)))
coh <- coh[stats::complete.cases(coh[, covs]), ]
flow <- rbind(flow, data.frame(Step = "Complete baseline confounders (eligible cohort)", N = nrow(coh)))

coh$A <- coh$Vaccine_t1
coh$Y_Shingles <- incident_any(coh$Shingles_t2, coh$Shingles_t3)
coh$Y_Headache <- incident_any(coh$Headache_t2, coh$Headache_t3)
coh$Y_Sequential <- ifelse(!is.na(coh$Shingles_t2) & coh$Shingles_t2 == 1 &
                             !is.na(coh$Headache_t3) & coh$Headache_t3 == 1, 1,
                           ifelse((!is.na(coh$Shingles_t2) & coh$Shingles_t2 == 0) |
                                    (!is.na(coh$Headache_t3) & coh$Headache_t3 == 0), 0, NA))

outcomes <- c(Y_Shingles = "Incident shingles", Y_Headache = "Incident headache",
              Y_Sequential = "Shingles followed by headache")

nco <- tcfg$negative_control_outcome
if (!is.null(nco) && nco %in% names(dat)) {
  n1 <- wave_slice(dat, w[["t1"]], nco, "t1"); n2 <- wave_slice(dat, w[["t2"]], nco, "t2")
  n3 <- wave_slice(dat, w[["t3"]], nco, "t3")
  coh <- coh %>% left_join(n1, by = "ID") %>% left_join(n2, by = "ID") %>% left_join(n3, by = "ID")
  coh$Y_NegControl <- ifelse(coh[[paste0(nco, "_t1")]] %in% 0,
                             incident_any(coh[[paste0(nco, "_t2")]], coh[[paste0(nco, "_t3")]]), NA)
  outcomes <- c(outcomes, Y_NegControl = paste("Negative control:", nco))
}

log_msg("Eligible cohort: %d (vaccinated %d, %.1f%%)", nrow(coh), sum(coh$A), 100 * mean(coh$A))

outcome_summary <- do.call(rbind, lapply(names(outcomes), function(o) {
  y <- coh[[o]]
  data.frame(Outcome = outcomes[[o]],
             Censored_pct = 100 * mean(is.na(y)),
             Events_vaccinated = sum(y[coh$A == 1] == 1, na.rm = TRUE),
             N_vaccinated_observed = sum(!is.na(y[coh$A == 1])),
             Events_unvaccinated = sum(y[coh$A == 0] == 1, na.rm = TRUE),
             N_unvaccinated_observed = sum(!is.na(y[coh$A == 0])))
}))
outcome_summary$Sparse_events <- pmin(outcome_summary$Events_vaccinated,
                                       outcome_summary$Events_unvaccinated) < 10
if (any(outcome_summary$Sparse_events)) {
  warning("Fewer than 10 events in an arm for: ",
          paste(outcome_summary$Outcome[outcome_summary$Sparse_events], collapse = "; "),
          ". Model-based estimates (g-formula/AIPW) may be unstable; interpret with caution.")
}
print(outcome_summary)

# ---- Weights, overlap and balance -----------------------------------------------------------
pt_main <- tte_estimate(coh, covs, "Y_Shingles", tcfg$trunc_quantiles, return_weights = TRUE)
wts <- attr(pt_main, "weights")
coh$ps <- wts$ps
coh$sw_a <- wts$sw_a
sw_trunc <- {
  q <- stats::quantile(coh$sw_a, tcfg$trunc_quantiles)
  pmin(pmax(coh$sw_a, q[1]), q[2])
}

weight_summary <- data.frame(
  Group = c("Vaccinated", "Unvaccinated"),
  PS_min = tapply(coh$ps, coh$A, min)[c("1", "0")],
  PS_max = tapply(coh$ps, coh$A, max)[c("1", "0")],
  Weight_mean = tapply(sw_trunc, coh$A, mean)[c("1", "0")],
  Weight_max = tapply(sw_trunc, coh$A, max)[c("1", "0")],
  N = as.numeric(table(coh$A)[c("1", "0")]),
  ESS = c(effective_sample_size(sw_trunc[coh$A == 1]), effective_sample_size(sw_trunc[coh$A == 0]))
)

mm <- stats::model.matrix(stats::as.formula(paste("~", paste(covs, collapse = " + "))), coh)[, -1, drop = FALSE]
pretty_term <- function(term) {
  vapply(term, function(t) {
    for (f in covs[vapply(covs, function(v) is.factor(coh[[v]]), logical(1))]) {
      if (startsWith(t, f)) return(sprintf("%s: %s", label_of(f), substring(t, nchar(f) + 1)))
    }
    if (t == "Male") return("Male sex")
    label_of(t)
  }, character(1), USE.NAMES = FALSE)
}
balance <- data.frame(
  Covariate = pretty_term(colnames(mm)),
  Mean_vaccinated = colMeans(mm[coh$A == 1, , drop = FALSE]),
  Mean_unvaccinated = colMeans(mm[coh$A == 0, , drop = FALSE]),
  SMD_unweighted = apply(mm, 2, weighted_smd, treat = coh$A),
  SMD_weighted = apply(mm, 2, weighted_smd, treat = coh$A, w = sw_trunc),
  row.names = NULL
)
log_msg("Max |SMD|: unweighted %.3f -> weighted %.3f",
        max(abs(balance$SMD_unweighted)), max(abs(balance$SMD_weighted)))

col_unw <- "#eb6834"; col_w <- "#2a78d6"
love <- rbind(data.frame(Covariate = balance$Covariate, SMD = balance$SMD_unweighted, Sample = "Unweighted"),
              data.frame(Covariate = balance$Covariate, SMD = balance$SMD_weighted, Sample = "IPT-weighted"))
love$Sample <- factor(love$Sample, levels = c("Unweighted", "IPT-weighted"))
love$Covariate <- factor(love$Covariate, levels = balance$Covariate[order(abs(balance$SMD_unweighted))])
p_love <- ggplot(love, aes(x = abs(SMD), y = Covariate, colour = Sample, shape = Sample)) +
  geom_vline(xintercept = 0.1, linetype = 2, colour = "#898781", linewidth = 0.4) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = c(Unweighted = col_unw, `IPT-weighted` = col_w)) +
  scale_shape_manual(values = c(Unweighted = 1, `IPT-weighted` = 16)) +
  labs(x = "Absolute standardized mean difference", y = NULL, colour = NULL, shape = NULL) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(colour = "#f0efec"))
ggsave(out_path("figures", "FigureS_love_plot.pdf"), p_love, width = 6.5, height = 0.18 * nrow(balance) + 1.6)
ggsave(out_path("figures", "FigureS_love_plot.png"), p_love, width = 6.5, height = 0.18 * nrow(balance) + 1.6, dpi = 300)

ov <- data.frame(ps = coh$ps, Group = factor(coh$A, c(1, 0), c("Vaccinated", "Unvaccinated")))
p_ov <- ggplot(ov, aes(x = ps, fill = Group, colour = Group)) +
  geom_density(alpha = 0.25, linewidth = 0.6, adjust = 1.2) +
  scale_fill_manual(values = c(Vaccinated = col_w, Unvaccinated = col_unw)) +
  scale_colour_manual(values = c(Vaccinated = col_w, Unvaccinated = col_unw)) +
  labs(x = "Propensity score", y = "Density", fill = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "top", panel.grid.minor = element_blank())
ggsave(out_path("figures", "FigureS_ps_overlap.pdf"), p_ov, width = 5.5, height = 3.8)
ggsave(out_path("figures", "FigureS_ps_overlap.png"), p_ov, width = 5.5, height = 3.8, dpi = 300)

# ---- Main effects ------------------------------------------------------------------------------
run_design <- function(d, outs, label) {
  point <- vapply(names(outs), function(o) tte_estimate(d, covs, o, tcfg$trunc_quantiles), numeric(8))
  log_msg("[%s] bootstrap: %d replicates", label, tcfg$n_boot)
  t0 <- Sys.time()
  boots <- parallel_map(seq_len(tcfg$n_boot), tte_boot_one, d = d, covs = covs,
                        outcomes = names(outs), trunc = tcfg$trunc_quantiles,
                        source_files = tte_files)
  log_msg("[%s] bootstrap finished in %.1f min", label,
          as.numeric(difftime(Sys.time(), t0, units = "mins")))
  do.call(rbind, lapply(names(outs), function(o) {
    bm <- sapply(boots, function(b) b[, o])
    rownames(bm) <- rownames(point)
    res <- tte_summarise(point[, o], bm, outs[[o]])
    res$Design <- label
    res
  }))
}

main <- run_design(coh, outcomes, "Primary (vaccinated by baseline)")

add_derived <- function(res) {
  res$NNT <- ifelse(res$RD != 0, 1 / abs(res$RD), NA)
  res$NNT_type <- ifelse(res$RD < 0, "benefit", "harm")
  ci_excl_0 <- !is.na(res$RD_L) & (res$RD_L > 0 | res$RD_U < 0)
  res$NNT_L <- ifelse(ci_excl_0, 1 / pmax(abs(res$RD_L), abs(res$RD_U)), NA)
  res$NNT_U <- ifelse(ci_excl_0, 1 / pmin(abs(res$RD_L), abs(res$RD_U)), NA)
  res$E_value_point <- e_value(res$RR)
  res$E_value_CI <- mapply(e_value_ci, res$RR, res$RR_L, res$RR_U)
  res
}
main <- add_derived(main)

format_effects <- function(res) {
  data.frame(
    Outcome = res$Outcome, Method = res$Method,
    `Risk, vaccinated (%)` = sprintf("%.2f", 100 * res$Risk_vaccinated),
    `Risk, unvaccinated (%)` = sprintf("%.2f", 100 * res$Risk_unvaccinated),
    `RD, % (95% CI)` = format_ci(100 * res$RD, 100 * res$RD_L, 100 * res$RD_U, 2),
    `RR (95% CI)` = format_ci(res$RR, res$RR_L, res$RR_U, 2),
    `VE, % (95% CI)` = format_ci(res$VE_pct, res$VE_L, res$VE_U, 1),
    `E-value (CI)` = sprintf("%.2f (%.2f)", res$E_value_point, res$E_value_CI),
    check.names = FALSE
  )
}
main_fmt <- format_effects(main)
print(main_fmt[main_fmt$Method == "AIPW", ], row.names = FALSE)

# ---- Sensitivity: untruncated weights (point estimates) -----------------------------------------
untrunc <- do.call(rbind, lapply(names(outcomes), function(o) {
  p <- tte_estimate(coh, covs, o, trunc = NULL)
  data.frame(Outcome = outcomes[[o]],
             IPW_RR = p["IPW_R1"] / p["IPW_R0"], AIPW_RR = p["AIPW_R1"] / p["AIPW_R0"],
             row.names = NULL)
}))

# ---- Subgroup analyses (IPW, robust SE) -----------------------------------------------------------
coh$Age_group <- cut(coh$Age, c(-Inf, 65, 75, Inf), right = FALSE, labels = c("<65", "65-74", ">=75"))
coh$Sex_group <- factor(coh$Male, c(0, 1), c("Female", "Male"))
coh$DM_group  <- factor(coh$Diabetes_Mellitus, c(0, 1), c("No diabetes", "Diabetes"))
coh$Cancer_group <- factor(coh$Cancer, c(0, 1), c("No cancer", "Cancer"))
subgroups <- c(Age_group = "Age, years", Sex_group = "Sex", DM_group = "Diabetes", Cancer_group = "Cancer")

subgroup_res <- list()
for (o in c("Y_Shingles", "Y_Headache")) {
  w_all <- tte_estimate(coh, covs, o, tcfg$trunc_quantiles, return_weights = TRUE)
  ww <- attr(w_all, "weights")
  d_obs <- coh[ww$U == 1, ]
  d_obs$w <- ww$w[ww$U == 1]
  d_obs$Y <- d_obs[[o]]
  for (sg in names(subgroups)) {
    d_obs$G <- d_obs[[sg]]
    des <- svydesign(ids = ~1, weights = ~w, data = d_obs)
    p_int <- tryCatch({
      fit_int <- svyglm(Y ~ A * G, design = des, family = quasipoisson())
      regTermTest(fit_int, ~A:G)$p[1]
    }, error = function(e) NA_real_)
    for (lv in levels(d_obs$G)) {
      sub_des <- subset(des, G == lv)
      dd <- d_obs[d_obs$G == lv, ]
      est <- tryCatch({
        if (sum(dd$Y[dd$A == 1]) == 0 || sum(dd$Y[dd$A == 0]) == 0) stop("zero events in an arm")
        f <- svyglm(Y ~ A, design = sub_des, family = quasipoisson())
        ci <- suppressMessages(stats::confint(f)["A", ])
        c(exp(stats::coef(f)["A"]), exp(ci))
      }, error = function(e) c(NA, NA, NA))
      subgroup_res[[length(subgroup_res) + 1]] <- data.frame(
        Outcome = outcomes[[o]], Subgroup = subgroups[[sg]], Level = lv,
        N = nrow(dd), Events_vaccinated = sum(dd$Y[dd$A == 1]),
        Events_unvaccinated = sum(dd$Y[dd$A == 0]),
        RR = est[1], RR_L = est[2], RR_U = est[3],
        VE_pct = 100 * (1 - est[1]), P_interaction = p_int, row.names = NULL)
    }
  }
}
subgroup_tab <- do.call(rbind, subgroup_res)
subgroup_tab$`RR (95% CI)` <- ifelse(is.na(subgroup_tab$RR), "NE",
                                     format_ci(subgroup_tab$RR, subgroup_tab$RR_L, subgroup_tab$RR_U, 2))

# ---- Sensitivity: new-user sequential design ----------------------------------------------------
nu <- cohort_all[cohort_all$Vaccine_t1 %in% 0 &
                   cohort_all$Shingles_t1 %in% 0 & cohort_all$Headache_t1 %in% 0 &
                   cohort_all$Shingles_t2 %in% 0 & cohort_all$Headache_t2 %in% 0 &
                   !is.na(cohort_all$Vaccine_t2), ]
nu <- nu[stats::complete.cases(nu[, covs]), ]
nu$A <- nu$Vaccine_t2
nu$Y_Shingles <- nu$Shingles_t3
nu$Y_Headache <- nu$Headache_t3
log_msg("New-user cohort: %d (initiators %d)", nrow(nu), sum(nu$A))
newuser <- if (sum(nu$A) >= 20 && nrow(nu) >= 200) {
  add_derived(run_design(nu, outcomes[c("Y_Shingles", "Y_Headache")], "New-user (initiation by t2)"))
} else {
  data.frame(Note = "Too few vaccine initiators for the new-user design")
}
flow <- rbind(flow, data.frame(Step = "New-user cohort (unvaccinated at t1, event-free at t1 and t2)",
                               N = nrow(nu)))

# ---- Output ---------------------------------------------------------------------------------------
save_workbook(list(
  Cohort_Flow = flow, Outcome_Summary = outcome_summary,
  Weights = weight_summary, Balance = balance,
  Effects_Formatted = main_fmt, Effects_Full = main,
  Subgroups = subgroup_tab, Untruncated_Weights = untrunc,
  NewUser_Design = newuser
), out_path("tables", "Table5_target_trial.xlsx"))

aipw <- main$Method == "AIPW"
docx_tabs <- list(
  list(title = "Table 5. Emulated target trial of shingles vaccination (doubly robust estimates)",
       data = main_fmt[aipw, setdiff(names(main_fmt), "Method")],
       note = sprintf(paste(
         "Augmented inverse probability weighted estimates accounting for confounding and loss to",
         "follow-up; 95%% CIs from %d bootstrap replicates re-estimating all models. Confounders: %s.",
         "RD, risk difference; RR, risk ratio; VE, vaccine effectiveness = (1 - RR) x 100;",
         "E-value for the point estimate (and for the CI limit closest to the null)."),
         tcfg$n_boot, paste(label_of(covs), collapse = ", "))),
  list(title = "Table S2. Estimates across analytic methods",
       data = main_fmt[, c("Outcome", "Method", "Risk, vaccinated (%)", "Risk, unvaccinated (%)",
                           "RD, % (95% CI)", "RR (95% CI)")],
       note = "Crude, IPW (stabilised, truncated weights), parametric g-formula and AIPW estimates."),
  list(title = "Table S3. Subgroup analyses (IPW-weighted risk ratios)",
       data = data.frame(subgroup_tab[, c("Outcome", "Subgroup", "Level", "N")],
                         `RR (95% CI)` = subgroup_tab$`RR (95% CI)`,
                         `P for interaction` = format_p(subgroup_tab$P_interaction), check.names = FALSE),
       note = "Weighted log-linear models with robust (sandwich) variance. NE, not estimable (no events in an arm).")
)
if (is.data.frame(newuser) && "Method" %in% names(newuser)) {
  nf <- format_effects(newuser)
  docx_tabs[[length(docx_tabs) + 1]] <- list(
    title = "Table S4. New-user sequential design (vaccine initiation between baseline and first follow-up)",
    data = nf[newuser$Method == "AIPW", setdiff(names(nf), "Method")],
    note = "Participants unvaccinated and event-free at baseline and first follow-up; outcomes at second follow-up.")
}
save_docx_tables(docx_tabs, out_path("tables", "Table5_target_trial.docx"))

save_session_info("05_target_trial")
