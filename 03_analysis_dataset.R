# 03_analysis_dataset.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Codes baseline covariates, imputes missing baseline covariates, builds follow-up, exposure, outcome, and mediator variables, and constructs the nested target trials.
# Input: output/data/02_HRS_cohort.RData
# Output: output/data/03_HRS_analysis_dataset.RData
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
library(tidyr)
library(mice)
# Output folder for intermediate datasets and check files (paths are relative to the repository root)
output_dir <- base::file.path("output", "data")
# Load the cohort selection data
base::load(base::file.path(output_dir, "02_HRS_cohort.RData"))
base::cat("HRS_Final_Base:", base::dim(HRS_Final_Base), "| HRS_Final_Long:", base::dim(HRS_Final_Long), "\n")
## Helper functions ----
# General pain severity in four categories (0 none, 1 mild, 2 moderate, 3 severe; participants not often troubled with pain are coded as none)
pain_sev <- function(freq, lev) dplyr::case_when(freq %in% 0 ~ 0, lev %in% 1:3 ~ lev, lev %in% 0 ~ 0, TRUE ~ NA_real_)
# Pain limiting usual activities (coded as no for participants without frequent pain; structural rather than true missingness)
pain_int <- function(freq, sev, int) dplyr::case_when(freq %in% 0 ~ 0, sev %in% 0 ~ 0, int %in% c(0, 1) ~ int, TRUE ~ NA_real_)
# Sequential exclusion helper (criteria are applied in order; each participant is counted under the first criterion met)
run_flow <- function(dat, rules, branch, start_label) {
  flow <- base::data.frame(Branch = branch, Step = 0L, Criterion = start_label, Excluded = NA_integer_, Remaining = base::nrow(dat))
  cur <- dat
  for(i in base::seq_along(rules)) {
    hit <- rules[[i]](cur) %in% TRUE
    cur <- cur[!hit, , drop = FALSE]
    flow <- dplyr::bind_rows(flow, base::data.frame(Branch = branch, Step = i, Criterion = base::names(rules)[i], Excluded = base::sum(hit), Remaining = base::nrow(cur)))
  }
  base::list(data = cur, flow = flow)
}
# Check the combinations of pain frequency and pain level
base::print(base::table(Pain_Frequency = HRS_Final_Base$Pain_Frequency, Pain_Level = HRS_Final_Base$Pain_Level, useNA = "ifany"))
## Baseline variables (Wave 9, 2008) ----
base9 <- HRS_Final_Base %>% dplyr::transmute(ID, Age, Age_End, Female = base::as.integer(Gender == "Female"), Race4 = dplyr::case_when(Hispanic == 1 ~ "Hispanic", Hispanic == 0 & Race_Ethnicity == 1 ~ "White", Hispanic == 0 & Race_Ethnicity == 2 ~ "Black", Hispanic == 0 & Race_Ethnicity == 3 ~ "Other", TRUE ~ NA_character_), Education = dplyr::case_when(Education == 0 ~ "Low", Education == 1 ~ "Medium", Education == 2 ~ "High", TRUE ~ NA_character_), Marital = Marital_Status, Residence, BMI, Smoking_Current, Drinking, Hypertension, Diabetes_Mellitus, Heart_Disease, Cancer, Chronic_Lung_Disease, Shingles_9 = Shingles, Headache_9 = Headache, Pain_Frequency, Pain_Severity = pain_sev(Pain_Frequency, Pain_Level), Pain_Interference = pain_int(Pain_Frequency, pain_sev(Pain_Frequency, Pain_Level), Pain_Interference), Back_Pain, Dizziness, Fatigue, Sleep_Rested = Sleep_Well_Rested, Sleep_Medication, CESD_8, Cognition_27, ADL_Score = ADL_Bathing + ADL_Eating + ADL_Dressing, Vaccine_9 = Shingles_Vaccine_Ever, Flu_Shot_9 = Flu_Shot_2Y, Chol_Test_9 = Cholesterol_Test_2Y, CRP_9 = CRP, Cystatin_9 = Cystatin, Proxy_9 = Proxy, Weight_Resp_9 = Weight_Resp, Weight_Combined_9 = Weight_Combined, Death_Status, Death_Year, Death_Month)
## Single imputation of baseline covariates by chained equations (missingness < 1.1% for each covariate; outcomes, exposures, vaccination, and biomarkers are not imputed) ----
imp_vars <- c("Race4", "Education", "Marital", "Residence", "BMI", "Smoking_Current", "Drinking", "Pain_Severity", "Pain_Interference", "Back_Pain", "Fatigue", "Sleep_Rested", "CESD_8", "ADL_Score")
pred_only <- c("Age", "Female", "Shingles_9", "Headache_9", "Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "Dizziness", "Sleep_Medication", "Cognition_27")
# Flag participants with any imputed covariate (for the complete-case sensitivity analyses)
base9$Imputed_Any <- base::as.integer(base::rowSums(base::is.na(base9[, imp_vars])) > 0)
base::print(base::sapply(imp_vars, function(v) base::sum(base::is.na(base9[[v]]))))
# Imputation dataset (binary and nominal variables as factors, ordinal variables as ordered factors)
imp_dat <- base9 %>% dplyr::select(ID, dplyr::all_of(pred_only), dplyr::all_of(imp_vars)) %>% dplyr::mutate(Race4 = base::factor(Race4, levels = c("White", "Black", "Hispanic", "Other")), Education = base::factor(Education, levels = c("Low", "Medium", "High")), Marital = base::factor(Marital), Residence = base::factor(Residence), Smoking_Current = base::factor(Smoking_Current), Drinking = base::factor(Drinking), Pain_Severity = base::factor(Pain_Severity, levels = 0:3, ordered = TRUE), Pain_Interference = base::factor(Pain_Interference), Back_Pain = base::factor(Back_Pain), Fatigue = base::factor(Fatigue), Sleep_Rested = base::factor(Sleep_Rested, levels = 1:3, ordered = TRUE))
# Imputation methods (predictive mean matching for continuous, logistic for binary, multinomial logistic for nominal, and proportional odds for ordinal variables)
meth <- mice::make.method(imp_dat)
meth["ID"] <- ""
pred <- mice::make.predictorMatrix(imp_dat)
pred[, "ID"] <- 0
imp <- mice::mice(imp_dat, m = 1, maxit = 10, method = meth, predictorMatrix = pred, seed = 20261202, printFlag = FALSE)
imp_done <- mice::complete(imp, 1)
# Convert imputed values back to numeric
to_num <- function(x) base::as.numeric(base::as.character(x))
base9_imp <- base9 %>% dplyr::select(-dplyr::all_of(imp_vars)) %>% dplyr::left_join(imp_done %>% dplyr::select(ID, dplyr::all_of(imp_vars)) %>% dplyr::mutate(Race4 = base::as.character(Race4), Education = base::as.character(Education), Marital = base::as.character(Marital), Residence = base::as.character(Residence), Smoking_Current = to_num(Smoking_Current), Drinking = to_num(Drinking), Pain_Severity = to_num(Pain_Severity), Pain_Interference = to_num(Pain_Interference), Back_Pain = to_num(Back_Pain), Fatigue = to_num(Fatigue), Sleep_Rested = to_num(Sleep_Rested)), by = "ID") %>% dplyr::mutate(Pain_Frequency = base::as.numeric(Pain_Severity > 0), Pain_Interference = base::ifelse(Pain_Severity == 0, 0, Pain_Interference))
base::cat("Missing covariate values after imputation:", base::sum(base::is.na(base9_imp[, imp_vars])), "| participants with imputed values:", base::sum(base9_imp$Imputed_Any), "\n")
# Derived baseline categories
base9_imp <- base9_imp %>% dplyr::mutate(Age_Group3 = base::cut(Age, breaks = c(-Inf, 65, 75, Inf), right = FALSE, labels = c("<65", "65-74", ">=75")), Age_75 = base::as.integer(Age >= 75), BMI_Cat = base::cut(BMI, breaks = c(-Inf, 25, 30, Inf), right = FALSE, labels = c("<25.0", "25.0-29.9", ">=30.0")))
## Follow-up variables in wide format (Waves 10-13) ----
# Variables available at every follow-up wave (interview status, proxy interview, age, cumulative herpes zoster history, vaccinations, falls, weights)
fu_general <- HRS_Final_Long %>% dplyr::filter(Wave %in% 10:13) %>% dplyr::select(ID, Wave, In_Wave, IW_Status, Proxy, Age, Shingles, Vaccine = Shingles_Vaccine_Ever, Flu_Shot = Flu_Shot_2Y, Fall_YN, Fall_Injury, Weight_Resp) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = c(In_Wave, IW_Status, Proxy, Age, Shingles, Vaccine, Flu_Shot, Fall_YN, Fall_Injury, Weight_Resp), names_sep = "_")
# Headache is asked of returning respondents at Waves 11 and 13 only (not asked at Waves 10 and 12)
fu_headache <- HRS_Final_Long %>% dplyr::filter(Wave %in% c(11, 13)) %>% dplyr::select(ID, Wave, Headache) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = Headache, names_prefix = "Headache_")
# Wave 11 (2012) symptom, psychological, cognitive, and functional mediators
med11 <- HRS_Final_Long %>% dplyr::filter(Wave == 11) %>% dplyr::transmute(ID, Pain_Frequency_11 = Pain_Frequency, Pain_Severity_11 = pain_sev(Pain_Frequency, Pain_Level), Pain_Interference_11 = pain_int(Pain_Frequency, pain_sev(Pain_Frequency, Pain_Level), Pain_Interference), Back_Pain_11 = Back_Pain, Dizziness_11 = Dizziness, Fatigue_11 = Fatigue, Sleep_Rested_11 = Sleep_Well_Rested, Sleep_Medication_11 = Sleep_Medication, CESD_8_11 = CESD_8, Cognition_27_11 = Cognition_27, ADL_Score_11 = ADL_Bathing + ADL_Eating + ADL_Dressing)
# Biomarkers (baseline from Wave 9, otherwise Wave 8 for half-sample A; mediator from Wave 10 for half-sample A, otherwise Wave 11 for half-sample B)
bio <- HRS_Final_Long %>% dplyr::filter(Wave %in% c(8, 10, 11)) %>% dplyr::select(ID, Wave, CRP, Cystatin) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = c(CRP, Cystatin), names_sep = "_")
## Exposure, outcome, and follow-up status variables ----
HRS_Analysis <- base9_imp %>% dplyr::left_join(fu_general, by = "ID") %>% dplyr::left_join(fu_headache, by = "ID") %>% dplyr::left_join(med11, by = "ID") %>% dplyr::left_join(bio, by = "ID") %>% dplyr::mutate(CRP_Base = dplyr::coalesce(CRP_9, CRP_8), Cystatin_Base = dplyr::coalesce(Cystatin_9, Cystatin_8), Bio_Base_Wave = dplyr::case_when(!base::is.na(CRP_9) ~ 9, !base::is.na(CRP_8) ~ 8, TRUE ~ NA_real_), CRP_Med = dplyr::coalesce(CRP_10, CRP_11), Cystatin_Med = dplyr::coalesce(Cystatin_10, Cystatin_11), Bio_Med_Wave = dplyr::case_when(!base::is.na(CRP_10) ~ 10, !base::is.na(CRP_11) ~ 11, TRUE ~ NA_real_))
# Herpes zoster nodes of the comparison panel models (cumulative history in 2008; new onset in 2008-2012 and 2012-2016 with participants with a prior history coded 0); at-risk versions are derived in 05_cross_lagged_analyses.R
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(HZ_Cum_11 = dplyr::case_when(Shingles_9 == 1 | Shingles_10 %in% 1 | Shingles_11 %in% 1 ~ 1, Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_New_9_11 = dplyr::case_when(Shingles_9 == 1 ~ 0, Shingles_10 %in% 1 | Shingles_11 %in% 1 ~ 1, Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_New_11_13 = dplyr::case_when(HZ_Cum_11 %in% 1 ~ 0, Shingles_12 %in% 1 | Shingles_13 %in% 1 ~ 1, HZ_Cum_11 %in% 0 & Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_))
# New-onset herpes zoster by wave (1 = no history at the previous wave and new report; 0 = no history at either wave; otherwise missing)
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(HZ_Inc_10 = dplyr::case_when(Shingles_9 == 0 & Shingles_10 %in% 1 ~ 1, Shingles_9 == 0 & Shingles_10 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_11 = dplyr::case_when(Shingles_10 %in% 0 & Shingles_11 %in% 1 ~ 1, Shingles_10 %in% 0 & Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_12 = dplyr::case_when(Shingles_11 %in% 0 & Shingles_12 %in% 1 ~ 1, Shingles_11 %in% 0 & Shingles_12 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_13 = dplyr::case_when(Shingles_12 %in% 0 & Shingles_13 %in% 1 ~ 1, Shingles_12 %in% 0 & Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_))
# Follow-up status by wave (interviewed, dead, alive but not interviewed; deaths are cumulative)
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(Status_10 = dplyr::case_when(In_Wave_10 %in% 1 ~ "Interviewed", IW_Status_10 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_11 = dplyr::case_when(In_Wave_11 %in% 1 ~ "Interviewed", IW_Status_11 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_12 = dplyr::case_when(In_Wave_12 %in% 1 ~ "Interviewed", IW_Status_12 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_13 = dplyr::case_when(In_Wave_13 %in% 1 ~ "Interviewed", IW_Status_13 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"))
base::cat("HRS_Analysis:", base::dim(HRS_Analysis), "| duplicated IDs:", base::sum(base::duplicated(HRS_Analysis$ID)), "\n")
## Nested target trials (time zero at Waves 10, 11, and 12; the Wave 10 trial is the single-trial analysis) ----
# Build one trial (exposure: unvaccinated at the previous wave and newly vaccinated at time zero; headache from the most recent headache assessment)
build_trial <- function(k) {
  d <- HRS_Analysis
  vac_prev <- if(k == 10) d$Vaccine_9 else d[[base::paste0("Vaccine_", k - 1)]]
  ha_ref <- if(k == 10) d$Headache_9 else d$Headache_11
  d <- d %>% dplyr::mutate(In_T0 = .data[[base::paste0("In_Wave_", k)]], IW_T0 = .data[[base::paste0("IW_Status_", k)]], HZ_T0 = .data[[base::paste0("Shingles_", k)]], Vac_T0 = .data[[base::paste0("Vaccine_", k)]], Vac_Prev = vac_prev, HA_Ref = ha_ref)
  rules <- base::list(
    "Died before time zero" = function(x) !(x$In_T0 %in% 1) & x$IW_T0 %in% c(5, 6),
    "Not interviewed at time zero" = function(x) !(x$In_T0 %in% 1),
    "Herpes zoster history or missing status at time zero" = function(x) !(x$HZ_T0 %in% 0),
    "Vaccinated or missing vaccination status at previous wave" = function(x) !(x$Vac_Prev %in% 0),
    "Missing vaccination status at time zero" = function(x) base::is.na(x$Vac_T0),
    "Headache or missing headache at most recent assessment" = function(x) !(x$HA_Ref %in% 0)
  )
  res <- run_flow(d, rules, base::paste0("Nested trial (time zero at Wave ", k, ")"), "Analytic cohort")
  e <- res$data
  later <- (k + 1):13
  ha_w <- base::intersect(c(11, 13), later)
  m_hz <- base::as.matrix(e[, base::paste0("Shingles_", later), drop = FALSE])
  m_ha <- base::as.matrix(e[, base::paste0("Headache_", ha_w), drop = FALSE])
  m_fall <- base::as.matrix(e[, base::paste0("Fall_YN_", later), drop = FALSE])
  any1 <- function(m) base::apply(m, 1, function(r) base::any(r %in% 1))
  anyobs <- function(m) base::apply(m, 1, function(r) base::any(!base::is.na(r)))
  # Outcomes: *_Event requires complete follow-up (observed at Wave 13); *_Event_Obs is defined when any follow-up wave is observed
  out <- base::data.frame(ID = e$ID, Trial = k, Vaccinated = base::as.integer(e$Vac_T0 == 1), Age_T0 = e[[base::paste0("Age_", k)]], Flu_T0 = e[[base::paste0("Flu_Shot_", k)]], HZ_Event = dplyr::case_when(any1(m_hz) ~ 1, e$Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Event_Obs = dplyr::case_when(any1(m_hz) ~ 1, anyobs(m_hz) ~ 0, TRUE ~ NA_real_), HA_Event = dplyr::case_when(any1(m_ha) ~ 1, e$Headache_13 %in% 0 ~ 0, TRUE ~ NA_real_), HA_Event_Obs = dplyr::case_when(any1(m_ha) ~ 1, anyobs(m_ha) ~ 0, TRUE ~ NA_real_), Fall_Event_Obs = dplyr::case_when(any1(m_fall) ~ 1, anyobs(m_fall) ~ 0, TRUE ~ NA_real_))
  base::list(data = out, flow = res$flow)
}
trial_list <- base::lapply(10:12, build_trial)
TTE_Nested <- dplyr::bind_rows(base::lapply(trial_list, function(x) x$data))
TTE_Flow <- dplyr::bind_rows(base::lapply(trial_list, function(x) x$flow))
base::print(TTE_Flow, row.names = FALSE)
## Checks ----
# Prevalence of headache by wave (observed values only)
base::cat("Headache, Wave 9:", base::sum(HRS_Analysis$Headache_9 == 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_9)), "| Wave 11:", base::sum(HRS_Analysis$Headache_11 %in% 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_11)), "| Wave 13:", base::sum(HRS_Analysis$Headache_13 %in% 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_13)), "\n")
# Events and denominators of new-onset herpes zoster by wave
for(v in c("HZ_Inc_10", "HZ_Inc_11", "HZ_Inc_12", "HZ_Inc_13", "HZ_New_9_11", "HZ_New_11_13")) base::cat(v, ": events", base::sum(HRS_Analysis[[v]] %in% 1), "/ denominator", base::sum(!base::is.na(HRS_Analysis[[v]])), "\n")
# Participants with biomarker data
base::cat("Baseline CRP available:", base::sum(!base::is.na(HRS_Analysis$CRP_Base)), "| mediator CRP available (Wave 10 or 11):", base::sum(!base::is.na(HRS_Analysis$CRP_Med)), "| mediator cystatin C available:", base::sum(!base::is.na(HRS_Analysis$Cystatin_Med)), "\n")
# Participants and events in each nested trial
tte_sum <- TTE_Nested %>% dplyr::group_by(Trial, Vaccinated) %>% dplyr::summarise(N = dplyr::n(), HZ_Events = base::sum(HZ_Event_Obs %in% 1), HZ_Observed = base::sum(!base::is.na(HZ_Event_Obs)), Headache_Events = base::sum(HA_Event_Obs %in% 1), Headache_Observed = base::sum(!base::is.na(HA_Event_Obs)), .groups = "drop")
base::print(tte_sum, n = Inf)
## Save the analysis dataset ----
data_path <- base::file.path(output_dir, "03_HRS_analysis_dataset.RData")
base::save(HRS_Analysis, TTE_Nested, TTE_Flow, file = data_path)
base::cat(base::sprintf("Analysis dataset saved to: %s\n", data_path))
base::cat("HRS_Analysis: one row per participant with the Wave 9 baseline (after imputation), Wave 10-13 follow-up, headache at Waves 11 and 13, Wave 11 mediators, biomarkers, herpes zoster nodes, and follow-up status\n")
base::cat("TTE_Nested: one row per participant and trial (Trial = 10, 11, or 12; Trial 10 is the single trial); baseline covariates are merged from HRS_Analysis by ID\n")
