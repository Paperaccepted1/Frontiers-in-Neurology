# 01_extract_variables.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Extracts the study variables for Wave 9 (2008) respondents from the harmonized HRS file, the RAND HRS Longitudinal File, and the HRS Core interview files.
# Input: data/HRS_harmonized_long.RData, data/randhrs1992_2022v2.dta, data/core/*.dta (see README)
# Output: output/data/01_HRS_extracted.RData, output/data/01_HRS_extraction_checks.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
library(tidyr)
library(haven)
library(openxlsx)
# Output folder for intermediate datasets and check files (paths are relative to the repository root)
output_dir <- base::file.path("output", "data")
if(!base::dir.exists(output_dir)) base::dir.create(output_dir, recursive = TRUE)
# Folder containing the HRS input files (see README)
hrs_dir <- "data"
# Harmonized long-format HRS file (object HRS_Data; one row per respondent and wave)
std_file <- base::file.path(hrs_dir, "HRS_harmonized_long.RData")
# RAND HRS Longitudinal File (interview status, proxy interview, nursing-home residence, weights, and age at the end of the interview)
rand_file <- base::file.path(hrs_dir, "randhrs1992_2022v2.dta")
# HRS Core interview files for Waves 9-13 (raw headache, herpes zoster, and shingles vaccine items)
raw_files <- c("9" = "core/h08f3b.dta", "10" = "core/hd10f6b.dta", "11" = "core/h12f3a.dta", "12" = "core/h14f2b.dta", "13" = "core/h16f2c.dta")
# Variable prefix of each Core wave (L = 2008, M = 2010, N = 2012, O = 2014, P = 2016)
raw_prefix <- c("9" = "l", "10" = "m", "11" = "n", "12" = "o", "13" = "p")
# Load the harmonized HRS data
if(base::file.exists(std_file)) {
  base::load(std_file)
  base::cat("Loaded:", std_file, "\n")
} else {
  base::stop(base::paste("File not found:", std_file))
}
base::cat("HRS_Data:", base::class(HRS_Data), base::dim(HRS_Data), "\n")
## Core variables from the harmonized HRS data ----
# Study waves (Wave 8 is used only for baseline CRP and cystatin C in biomarker half-sample A; Waves 9-13 cover 2008-2016)
study_waves <- 8:13
# Identifiers
id_wave_vars <- c("ID", "Wave", "Interview_Year", "Interview_Month")
# Exposures (cumulative herpes zoster history and shingles vaccination)
exposure_vars <- c("Shingles", "Shingles_Vaccine_Ever")
# Outcome (persistent headache)
outcome_vars <- c("Headache")
# Demographic variables
demo_vars <- c("Age", "Birth_Year", "Gender", "Race_Ethnicity", "Hispanic", "Education", "Marital_Status", "Residence")
# Health behaviours
behavior_vars <- c("BMI", "Smoking_Current", "Drinking")
# Chronic conditions
disease_vars <- c("Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease")
# Pain and somatic symptom mediators
symptom_vars <- c("Pain_Frequency", "Pain_Level", "Pain_Interference", "Back_Pain", "Dizziness", "Fatigue")
# Sleep, depressive symptom, cognition, and ADL mediators (Cognition_27 = immediate recall + delayed recall + serial 7s + backward counting from 20)
psych_vars <- c("Sleep_Well_Rested", "Sleep_Medication", "CESD_8", "Cognition_Word_Recall", "Cognition_Serial7", "Cognition_BWC20", "Cognition_27", "ADL_Bathing", "ADL_Eating", "ADL_Dressing")
# Biomarker mediators
biomarker_vars <- c("CRP", "Cystatin")
# Target trial variables (influenza vaccination and cholesterol testing as markers of healthcare use; falls and fall injury as negative-control outcomes)
tte_vars <- c("Flu_Shot_2Y", "Cholesterol_Test_2Y", "Fall_YN", "Fall_Injury")
# Death variables
death_vars <- c("Death_Status", "Death_Year", "Death_Month")
all_vars <- base::unique(c(id_wave_vars, exposure_vars, outcome_vars, demo_vars, behavior_vars, disease_vars, symptom_vars, psych_vars, biomarker_vars, tte_vars, death_vars))
existing_vars <- all_vars[all_vars %in% base::names(HRS_Data)]
missing_vars <- base::setdiff(all_vars, existing_vars)
base::cat("Variables found in the harmonized data:", base::length(existing_vars), "\n")
if(base::length(missing_vars) > 0) base::cat("Variables not found in the harmonized data:", base::paste(missing_vars, collapse = ", "), "\n")
# Restrict to the study waves and harmonize the types of ID and wave
HRS_Core <- HRS_Data %>% dplyr::select(dplyr::any_of(all_vars)) %>% dplyr::filter(Wave %in% study_waves) %>% dplyr::mutate(ID = base::as.numeric(ID), Wave = base::as.integer(Wave))
base::cat("Harmonized data: waves", base::paste(base::sort(base::unique(HRS_Core$Wave)), collapse = ","), "| rows", base::nrow(HRS_Core), "| participants", base::length(base::unique(HRS_Core$ID)), "\n")
# Check that ID and wave identify rows uniquely
base::cat("Duplicated ID-wave rows in the harmonized data:", base::sum(base::duplicated(HRS_Core[, c("ID", "Wave")])), "\n")
# Free memory
base::rm(HRS_Data)
invisible(base::gc())
## Interview status, proxy interview, nursing-home residence, and weights from the RAND HRS Longitudinal File ----
# Read the variable names only
rand_names <- base::names(haven::read_dta(rand_file, n_max = 0))
# Variables needed: response in wave, interview status, proxy interview, nursing-home residence at interview, respondent weight, combined weight including nursing-home residents, and age at the end of the interview
rand_pats <- c("inw{w}", "r{w}iwstat", "r{w}proxy", "r{w}nhmliv", "r{w}wtresp", "r{w}wtcrnh", "r{w}agey_e")
rand_cols <- c("hhidpn", base::unlist(base::lapply(rand_pats, function(p) base::sapply(study_waves, function(w) base::gsub("{w}", w, p, fixed = TRUE)))))
rand_keep <- base::intersect(rand_cols, rand_names)
if(base::length(base::setdiff(rand_cols, rand_names)) > 0) base::cat("Variables not found in the RAND file:", base::paste(base::setdiff(rand_cols, rand_names), collapse = ", "), "\n")
# Read the required columns only, drop value labels, and convert to numeric
rand_raw <- haven::read_dta(rand_file, col_select = dplyr::all_of(rand_keep)) %>% dplyr::mutate(dplyr::across(dplyr::everything(), ~ base::as.numeric(haven::zap_labels(.x))))
base::cat("RAND file:", base::dim(rand_raw), "\n")
# Reshape from wide to long format (one row per respondent and wave)
admin_list <- base::lapply(study_waves, function(w) {
  g <- function(p) {
    v <- base::gsub("{w}", w, p, fixed = TRUE)
    if(v %in% base::names(rand_raw)) rand_raw[[v]] else NA_real_
  }
  base::data.frame(ID = rand_raw$hhidpn, Wave = base::as.integer(w), In_Wave = g("inw{w}"), IW_Status = g("r{w}iwstat"), Proxy = g("r{w}proxy"), Nursing_Home_Live = g("r{w}nhmliv"), Weight_Resp = g("r{w}wtresp"), Weight_Combined = g("r{w}wtcrnh"), Age_End = g("r{w}agey_e"))
})
HRS_Admin <- dplyr::bind_rows(admin_list)
# IDs of Wave 9 (2008) respondents (the cohort is defined at Wave 9)
w9_ids <- HRS_Admin %>% dplyr::filter(Wave == 9, In_Wave == 1) %>% dplyr::pull(ID)
base::cat("RAND Wave 9 respondents:", base::length(w9_ids), "\n")
base::cat("Wave 9 rows in the harmonized data:", base::sum(HRS_Core$Wave == 9), "| matched:", base::sum(HRS_Core$ID[HRS_Core$Wave == 9] %in% w9_ids), "\n")
# Keep all Wave 8-13 records of Wave 9 respondents, including waves after death or non-response
HRS_Admin <- HRS_Admin %>% dplyr::filter(ID %in% w9_ids)
base::rm(rand_raw, admin_list)
invisible(base::gc())
## Raw Core items for headache, herpes zoster, and shingles vaccination ----
# Read the raw items of one wave (case-insensitive variable matching)
read_raw_wave <- function(w) {
  f <- base::file.path(hrs_dir, raw_files[[w]])
  nm <- base::names(haven::read_dta(f, n_max = 0))
  p <- raw_prefix[[w]]
  want <- c("hhid", "pn", base::paste0(p, c("c147", "c240", "c246")))
  hit <- nm[base::tolower(nm) %in% want]
  d <- haven::read_dta(f, col_select = dplyr::all_of(hit))
  base::names(d) <- base::tolower(base::names(d))
  # Keep the variable labels
  lab <- base::data.frame(Wave = base::as.integer(w), Raw_Variable = base::names(d), Raw_Label = base::sapply(d, function(x) {
    l <- base::attr(x, "label")
    if(base::is.null(l)) NA_character_ else base::as.character(l)
  }), row.names = NULL)
  g <- function(v) if(v %in% base::names(d)) base::as.numeric(haven::zap_labels(d[[v]])) else NA_real_
  # Raw codes are kept unchanged (1 = yes, 5 = no, 8 = don't know, 9 = refused)
  out <- base::data.frame(ID = base::as.numeric(d$hhid) * 1000 + base::as.numeric(d$pn), Wave = base::as.integer(w), Headache_Raw = g(base::paste0(p, "c147")), Shingles_Raw = g(base::paste0(p, "c240")), Shingles_Vaccine_Raw = g(base::paste0(p, "c246")))
  base::cat("Core file", raw_files[[w]], "rows:", base::nrow(out), "| variables:", base::paste(hit, collapse = ", "), "\n")
  base::list(data = out, label = lab)
}
raw_results <- base::lapply(base::names(raw_files), read_raw_wave)
HRS_Raw <- dplyr::bind_rows(base::lapply(raw_results, function(x) x$data))
raw_label_tab <- dplyr::bind_rows(base::lapply(raw_results, function(x) x$label))
base::cat("Duplicated ID-wave rows in the Core items:", base::sum(base::duplicated(HRS_Raw[, c("ID", "Wave")])), "\n")
## Merge the extracted data ----
HRS_Ext <- HRS_Admin %>% dplyr::left_join(HRS_Core, by = c("ID", "Wave")) %>% dplyr::left_join(HRS_Raw, by = c("ID", "Wave")) %>% dplyr::arrange(ID, Wave) %>% dplyr::mutate(Data_Source = "HRS")
base::cat("HRS_Ext after merging:", base::dim(HRS_Ext), "| Participants:", base::length(base::unique(HRS_Ext$ID)), "\n")
## Extraction checks ----
# Number of non-missing values and percentage missing by wave (respondents in each wave only)
wave_stats_function <- function(dat) {
  stat_vars <- base::setdiff(base::names(dat), c("ID", "Wave", "Data_Source"))
  dat %>% dplyr::filter(In_Wave == 1) %>% dplyr::group_by(Wave) %>% dplyr::summarise(N_Interviewed = dplyr::n(), dplyr::across(dplyr::all_of(stat_vars), ~ base::sum(!base::is.na(.x))), .groups = "drop") %>% tidyr::pivot_longer(cols = dplyr::all_of(stat_vars), names_to = "Variable", values_to = "N_Valid") %>% dplyr::mutate(Missing_Pct = base::round((1 - N_Valid / N_Interviewed) * 100, 2)) %>% dplyr::select(Wave, N_Interviewed, Variable, N_Valid, Missing_Pct) %>% dplyr::arrange(Variable, Wave)
}
wave_stats <- wave_stats_function(HRS_Ext)
# Frequency table helper
count_tab <- function(x, item, wave) {
  t <- base::table(x, useNA = "ifany")
  base::data.frame(Measure = item, Wave = wave, Category = base::ifelse(base::is.na(base::names(t)), "Missing", base::names(t)), N = base::as.numeric(t), row.names = NULL) %>% dplyr::mutate(Percent = base::round(N / base::sum(N) * 100, 1))
}
# Interview status labels
iw_label <- function(x) dplyr::case_when(x == 0 ~ "0 not applicable", x == 1 ~ "1 interviewed, alive", x == 2 ~ "2 interviewed, died after interview", x == 3 ~ "3 proxy interview, deceased", x == 4 ~ "4 not interviewed, alive", x == 5 ~ "5 died since previous wave, not interviewed", x == 6 ~ "6 died in an earlier wave", x == 7 ~ "7 dropped from sample", TRUE ~ NA_character_)
# Wave 9 respondents, with Wave 8 biomarkers to identify the source wave of baseline biomarkers
crp_w8 <- HRS_Ext %>% dplyr::filter(Wave == 8) %>% dplyr::select(ID, CRP_W8 = CRP, Cystatin_W8 = Cystatin)
w9 <- HRS_Ext %>% dplyr::filter(Wave == 9, In_Wave == 1) %>% dplyr::left_join(crp_w8, by = "ID")
# Age groups at Wave 9 (as in Supplementary Table S2; age at the start of the interview)
age_cut <- base::cut(w9$Age, breaks = c(-Inf, 50, 55, 60, 65, 70, 75, 80, 85, 90, Inf), right = FALSE, labels = c("<50", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", ">=90"))
age_6085 <- dplyr::case_when(w9$Age >= 60 & w9$Age <= 85 ~ "60-85 years", !base::is.na(w9$Age) ~ "Outside 60-85 years", TRUE ~ NA_character_)
proxy_lab <- dplyr::case_when(w9$Proxy == 0 ~ "Self-reported", w9$Proxy == 1 ~ "Proxy", w9$Proxy == 2 ~ "Partial proxy", TRUE ~ NA_character_)
nh_lab <- dplyr::case_when(w9$Nursing_Home_Live == 0 ~ "No", w9$Nursing_Home_Live == 1 ~ "Yes", TRUE ~ NA_character_)
bio_lab <- dplyr::case_when(!base::is.na(w9$CRP) ~ "Measured at Wave 9", !base::is.na(w9$CRP_W8) ~ "Measured at Wave 8", TRUE ~ "No CRP")
# Sample checks
sample_check <- dplyr::bind_rows(count_tab(age_cut, "Wave 9 age distribution", 9), count_tab(age_6085, "Wave 9 age 60-85 years", 9), count_tab(proxy_lab, "Wave 9 proxy interview", 9), count_tab(nh_lab, "Wave 9 nursing-home residence", 9), count_tab(w9$Shingles, "Wave 9 cumulative herpes zoster history", 9), count_tab(w9$Headache, "Wave 9 persistent headache", 9), count_tab(w9$Shingles_Vaccine_Ever, "Wave 9 shingles vaccination", 9), count_tab(bio_lab, "Source wave of baseline CRP", 9), dplyr::bind_rows(base::lapply(10:13, function(w) count_tab(iw_label(HRS_Ext$IW_Status[HRS_Ext$Wave == w]), "Interview status of Wave 9 respondents", w))))
# Print the Wave 9 age distribution and key counts
base::print(sample_check %>% dplyr::filter(Wave == 9), row.names = FALSE)
# Cross-tabulate raw items against the harmonized variables
raw_check <- dplyr::bind_rows(
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Headache_Raw, Harmonized_Value = Headache, name = "N") %>% dplyr::mutate(Item = "Headache", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c147"), Harmonized_Variable = "Headache"),
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Shingles_Raw, Harmonized_Value = Shingles, name = "N") %>% dplyr::mutate(Item = "Herpes zoster", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c240"), Harmonized_Variable = "Shingles"),
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Shingles_Vaccine_Raw, Harmonized_Value = Shingles_Vaccine_Ever, name = "N") %>% dplyr::mutate(Item = "Shingles vaccine", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c246"), Harmonized_Variable = "Shingles_Vaccine_Ever")
) %>% dplyr::left_join(raw_label_tab, by = c("Wave", "Raw_Variable")) %>% dplyr::select(Item, Wave, Raw_Variable, Raw_Label, Harmonized_Variable, Raw_Code, Harmonized_Value, N) %>% dplyr::arrange(Item, Wave, Raw_Code, Harmonized_Value)
# Save the extraction checks (variable counts by wave, sample checks, raw item checks)
output_path <- base::file.path(output_dir, "01_HRS_extraction_checks.xlsx")
openxlsx::write.xlsx(base::list("Variable counts by wave" = wave_stats, "Sample checks" = sample_check, "Raw item checks" = raw_check), output_path, rowNames = FALSE)
base::cat(base::sprintf("\nExtraction checks saved to: %s\n", output_path))
# Save the extracted data
data_path <- base::file.path(output_dir, "01_HRS_extracted.RData")
base::save(HRS_Ext, file = data_path)
base::cat(base::sprintf("Extracted data saved to: %s\n", data_path))
# Free memory
base::rm(list = c("HRS_Core", "HRS_Admin", "HRS_Raw", "raw_results", "crp_w8", "w9"))
invisible(base::gc())
base::cat("HRS_Ext: Wave 8-13 long-format data of Wave 9 respondents (one row per respondent and wave) with harmonized variables, RAND interview status, proxy, nursing-home residence, weights, and raw Core items\n")
