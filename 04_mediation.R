# =============================================================================
# 04  Longitudinal causal mediation: shingles -> intermediate factor -> headache
#
# Corrections relative to a cross-sectional single-wave design
#   * Temporal ordering: exposure at t1, mediator at t2, outcome at t3.
#   * Baseline mediator and baseline outcome are adjusted for (VanderWeele,
#     Epidemiology 2015); a second analysis restricts to participants free of
#     headache at baseline.
#   * Exposure-mediator interaction is allowed in the outcome model; effects are
#     reported as average natural direct/indirect effects on the risk-difference
#     scale.
#   * Total effect and proportion mediated are taken from the same
#     potential-outcome framework (risk-difference scale). Dividing an ACME on
#     the probability scale by a log-odds coefficient is not valid.
#   * Multiplicity: Benjamini-Hochberg FDR across mediators within population.
#   * Sensitivity to unmeasured mediator-outcome confounding (Imai et al.) for
#     FDR-significant continuous mediators.
#   * Missing categorical covariates are left missing (no ad hoc recoding).
# =============================================================================

source("config.R")
source(file.path("R", "utils.R"))
source(file.path("R", "mediation_fun.R"))

log_header("04  Longitudinal causal mediation analysis")

mcfg <- CONFIG$mediation
covs <- CONFIG$mediation_covariates
w    <- CONFIG$waves

dat  <- load_analysis_data()
dat  <- log_transform_vars(dat, CONFIG$log_transform)
meds <- intersect(mcfg$mediators, names(dat))

t1 <- wave_slice(dat, w[["t1"]], c("Shingles", "Headache", meds), "t1")
t1 <- merge(t1, dat[dat$Wave == w[["t1"]], c("ID", covs)], by = "ID")
t2 <- wave_slice(dat, w[["t2"]], meds, "t2")
t3 <- wave_slice(dat, w[["t3"]], "Headache", "t3")
panel <- t1 %>% inner_join(t2, by = "ID") %>% inner_join(t3, by = "ID")
panel <- panel[!is.na(panel$Shingles_t1) & !is.na(panel$Headache_t3), ]
for (v in intersect(c("Age", "BMI"), covs)) panel[[v]] <- as.numeric(scale(panel[[v]]))

log_msg("Participants with exposure (wave %s) and outcome (wave %s): %d",
        w[["t1"]], w[["t3"]], nrow(panel))

populations <- c("All participants", "Headache-free at baseline")
tasks <- unlist(lapply(populations, function(p) lapply(meds, function(m)
  list(mediator = m, population = p))), recursive = FALSE)

med_files <- c("config.R", file.path("R", "utils.R"), file.path("R", "mediation_fun.R"))
t0 <- Sys.time()
res <- parallel_map(tasks, run_mediation_task, panel = panel, covs = covs, mcfg = mcfg,
                    source_files = med_files, packages = "mediation")
res <- dplyr::bind_rows(res)
log_msg("Mediation models finished in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins")))

ok <- res$Status == "OK"
res$ACME_P_FDR <- NA_real_
for (p in populations) {
  sel <- ok & res$Population == p
  res$ACME_P_FDR[sel] <- stats::p.adjust(res$ACME_P[sel], method = "BH")
}
res$Prop_mediated_valid <- ok & sign(res$ACME) == sign(res$Total)

# ---- Sensitivity analysis -------------------------------------------------------------
sens_tasks <- lapply(which(ok & res$ACME_P_FDR < mcfg$fdr_alpha &
                             res$Mediator_type == "continuous (linear)"),
                     function(i) list(mediator = res$Mediator[i], population = res$Population[i]))
sens <- if (length(sens_tasks) > 0) {
  dplyr::bind_rows(parallel_map(sens_tasks, run_medsens_task, panel = panel, covs = covs,
                                mcfg = mcfg, source_files = med_files, packages = "mediation"))
} else data.frame(Note = "No FDR-significant continuous mediator")

# ---- Formatting -------------------------------------------------------------------------
fmt <- function(e, l, u) ifelse(is.na(e), NA, format_ci(e, l, u, 4))
pretty <- res[ok, ] %>%
  arrange(Population, ACME_P) %>%
  transmute(
    Population, Mediator = label_of(Mediator), N,
    `Total effect (95% CI)` = fmt(Total, Total_L, Total_U),
    `NDE (95% CI)` = fmt(ADE, ADE_L, ADE_U),
    `NIE (95% CI)` = fmt(ACME, ACME_L, ACME_U),
    `NIE P` = format_p(ACME_P),
    `NIE P (FDR)` = format_p(ACME_P_FDR),
    `Proportion mediated, %` = ifelse(Prop_mediated_valid,
                                      sprintf("%.1f (%.1f, %.1f)", 100 * Prop_mediated,
                                              100 * Prop_L, 100 * Prop_U), "NA"),
    `Interaction P` = format_p(Interaction_P)
  )

sig <- res[ok & res$ACME_P_FDR < mcfg$fdr_alpha, ]
if (nrow(sig) > 0) {
  log_msg("FDR-significant indirect effects (q < %.2f):", mcfg$fdr_alpha)
  for (i in seq_len(nrow(sig))) {
    log_msg("  [%s] %s: NIE = %.4f (%.4f, %.4f), q = %.3g", sig$Population[i], sig$Mediator[i],
            sig$ACME[i], sig$ACME_L[i], sig$ACME_U[i], sig$ACME_P_FDR[i])
  }
} else {
  log_msg("No FDR-significant indirect effects.")
}

summary_tab <- res %>% group_by(Population) %>%
  summarise(Mediators_tested = n(), Successful = sum(Status == "OK"),
            Nominal_P_lt_0.05 = sum(ACME_P < 0.05, na.rm = TRUE),
            FDR_significant = sum(ACME_P_FDR < mcfg$fdr_alpha, na.rm = TRUE), .groups = "drop")

save_workbook(list(Summary = summary_tab, Formatted = pretty, Full_Results = res,
                   Sensitivity_medsens = sens),
              out_path("tables", "Table4_mediation.xlsx"))

save_docx_tables(lapply(populations, function(p) list(
  title = sprintf("Table 4%s. Mediation of the shingles-headache association (%s)",
                  ifelse(p == populations[1], "a", "b"), tolower(p)),
  data = pretty[pretty$Population == p, -1],
  note = sprintf(paste(
    "Exposure at wave %s, mediator at wave %s, outcome at wave %s. Effects are risk differences",
    "from probit outcome models adjusted for the baseline mediator%s and %s.",
    "Percentile CIs from %d bootstrap samples. NDE/NIE, natural direct/indirect effect;",
    "FDR, Benjamini-Hochberg false discovery rate. Proportion mediated is shown only when",
    "NIE and total effect share the same sign."),
    w[["t1"]], w[["t2"]], w[["t3"]],
    ifelse(p == populations[1], ", baseline headache", ""),
    paste(label_of(covs), collapse = ", "), mcfg$n_sims)
)), out_path("tables", "Table4_mediation.docx"))

save_session_info("04_mediation")
