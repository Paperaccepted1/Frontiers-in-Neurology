# Data preparation for the study of herpes zoster and persistent headache in the Health and Retirement Study (HRS).
# HRS data are available after registration at https://hrsdata.isr.umich.edu. Input files are expected in the folder 'data':
# HRS_harmonized_long.RData (long-format file, one row per respondent-wave, built from the Harmonized HRS with harmonized variable names),
# randhrs1992_2022v2.dta (RAND HRS Longitudinal File 2022, Version 2) and the 2008-2016 core interview files.
# Stage 1 extracts harmonized variables, RAND interview status variables and raw core items for Wave 9 (2008) respondents.
base::rm(list = base::ls())
library(dplyr)
library(tidyr)
library(haven)
library(openxlsx)
output_dir <- "."
hrs_dir <- "data"
std_file <- base::file.path(hrs_dir, "HRS_harmonized_long.RData")
rand_file <- base::file.path(hrs_dir, "randhrs1992_2022v2.dta")
raw_files <- c("9" = "h08f3b.dta", "10" = "hd10f6b.dta", "11" = "h12f3a.dta", "12" = "h14f2b.dta", "13" = "h16f2c.dta")
raw_prefix <- c("9" = "l", "10" = "m", "11" = "n", "12" = "o", "13" = "p")
if(base::file.exists(std_file)) {
  base::load(std_file, envir = .GlobalEnv)
  base::cat("Loaded:", std_file, "\n")
} else {
  base::stop(base::paste("File not found:", std_file))
}
base::cat("HRS_Data:", base::class(HRS_Data), base::dim(HRS_Data), "\n")
# Harmonized variables for Waves 8-13; Wave 8 is used only for baseline biomarkers in half-sample A.
study_waves <- 8:13
id_wave_vars <- c("ID", "Wave", "Interview_Year", "Interview_Month")
exposure_vars <- c("Shingles", "Shingles_Vaccine_Ever")
outcome_vars <- c("Headache")
demo_vars <- c("Age", "Birth_Year", "Gender", "Race_Ethnicity", "Hispanic", "Education", "Marital_Status", "Residence")
behavior_vars <- c("BMI", "Smoking_Current", "Drinking")
disease_vars <- c("Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease")
symptom_vars <- c("Pain_Frequency", "Pain_Level", "Pain_Interference", "Back_Pain", "Dizziness", "Fatigue")
psych_vars <- c("Sleep_Well_Rested", "Sleep_Medication", "CESD_8", "Cognition_Word_Recall", "Cognition_Serial7", "Cognition_BWC20", "Cognition_27", "ADL_Bathing", "ADL_Eating", "ADL_Dressing")
biomarker_vars <- c("CRP", "Cystatin")
tte_vars <- c("Flu_Shot_2Y", "Cholesterol_Test_2Y", "Fall_YN", "Fall_Injury")
death_vars <- c("Death_Status", "Death_Year", "Death_Month")
all_vars <- base::unique(c(id_wave_vars, exposure_vars, outcome_vars, demo_vars, behavior_vars, disease_vars, symptom_vars, psych_vars, biomarker_vars, tte_vars, death_vars))
existing_vars <- all_vars[all_vars %in% base::names(HRS_Data)]
missing_vars <- base::setdiff(all_vars, existing_vars)
base::cat("Variables found in the harmonized data:", base::length(existing_vars), "\n")
if(base::length(missing_vars) > 0) base::cat("Variables not found in the harmonized data:", base::paste(missing_vars, collapse = ", "), "\n")
HRS_Core <- HRS_Data %>% dplyr::select(dplyr::any_of(all_vars)) %>% dplyr::filter(Wave %in% study_waves) %>% dplyr::mutate(ID = base::as.numeric(ID), Wave = base::as.integer(Wave))
base::cat("Harmonized data extracted: waves", base::paste(base::sort(base::unique(HRS_Core$Wave)), collapse = ","), "| rows", base::nrow(HRS_Core), "| individuals", base::length(base::unique(HRS_Core$ID)), "\n")
base::cat("Duplicated ID-wave rows in harmonized data:", base::sum(base::duplicated(HRS_Core[, c("ID", "Wave")])), "\n")
base::rm(HRS_Data)
invisible(base::gc())
# Interview status, proxy interview, nursing-home residence, weights and age from the RAND HRS Longitudinal File, restricted to Wave 9 respondents.
rand_names <- base::names(haven::read_dta(rand_file, n_max = 0))
rand_pats <- c("inw{w}", "r{w}iwstat", "r{w}proxy", "r{w}nhmliv", "r{w}wtresp", "r{w}wtcrnh", "r{w}agey_e")
rand_cols <- c("hhidpn", base::unlist(base::lapply(rand_pats, function(p) base::sapply(study_waves, function(w) base::gsub("{w}", w, p, fixed = TRUE)))))
rand_keep <- base::intersect(rand_cols, rand_names)
if(base::length(base::setdiff(rand_cols, rand_names)) > 0) base::cat("Variables not found in the RAND file:", base::paste(base::setdiff(rand_cols, rand_names), collapse = ", "), "\n")
rand_raw <- haven::read_dta(rand_file, col_select = dplyr::all_of(rand_keep)) %>% dplyr::mutate(dplyr::across(dplyr::everything(), ~ base::as.numeric(haven::zap_labels(.x))))
base::cat("RAND file read:", base::dim(rand_raw), "\n")
admin_list <- base::lapply(study_waves, function(w) {
  g <- function(p) {
    v <- base::gsub("{w}", w, p, fixed = TRUE)
    if(v %in% base::names(rand_raw)) rand_raw[[v]] else NA_real_
  }
  base::data.frame(ID = rand_raw$hhidpn, Wave = base::as.integer(w), In_Wave = g("inw{w}"), IW_Status = g("r{w}iwstat"), Proxy = g("r{w}proxy"), Nursing_Home_Live = g("r{w}nhmliv"), Weight_Resp = g("r{w}wtresp"), Weight_Combined = g("r{w}wtcrnh"), Age_End = g("r{w}agey_e"))
})
HRS_Admin <- dplyr::bind_rows(admin_list)
w9_ids <- HRS_Admin %>% dplyr::filter(Wave == 9, In_Wave == 1) %>% dplyr::pull(ID)
base::cat("RAND Wave 9 respondents:", base::length(w9_ids), "\n")
base::cat("Harmonized Wave 9 rows:", base::sum(HRS_Core$Wave == 9), "| matched:", base::sum(HRS_Core$ID[HRS_Core$Wave == 9] %in% w9_ids), "\n")
HRS_Admin <- HRS_Admin %>% dplyr::filter(ID %in% w9_ids)
base::rm(rand_raw, admin_list)
invisible(base::gc())
# Raw core items for headache (C147), shingles (C240) and shingles vaccination (C246) used to verify the harmonized variables.
read_raw_wave <- function(w) {
  f <- base::file.path(hrs_dir, raw_files[[w]])
  nm <- base::names(haven::read_dta(f, n_max = 0))
  p <- raw_prefix[[w]]
  want <- c("hhid", "pn", base::paste0(p, c("c147", "c240", "c246")))
  hit <- nm[base::tolower(nm) %in% want]
  d <- haven::read_dta(f, col_select = dplyr::all_of(hit))
  base::names(d) <- base::tolower(base::names(d))
  lab <- base::data.frame(Wave = base::as.integer(w), Raw_Variable = base::names(d), Raw_Label = base::sapply(d, function(x) {
    l <- base::attr(x, "label")
    if(base::is.null(l)) NA_character_ else base::as.character(l)
  }), row.names = NULL)
  g <- function(v) if(v %in% base::names(d)) base::as.numeric(haven::zap_labels(d[[v]])) else NA_real_
  out <- base::data.frame(ID = base::as.numeric(d$hhid) * 1000 + base::as.numeric(d$pn), Wave = base::as.integer(w), Headache_Raw = g(base::paste0(p, "c147")), Shingles_Raw = g(base::paste0(p, "c240")), Shingles_Vaccine_Raw = g(base::paste0(p, "c246")))
  base::cat("Raw file", raw_files[[w]], "rows:", base::nrow(out), "| matched variables:", base::paste(hit, collapse = ", "), "\n")
  base::list(data = out, label = lab)
}
raw_results <- base::lapply(base::names(raw_files), read_raw_wave)
HRS_Raw <- dplyr::bind_rows(base::lapply(raw_results, function(x) x$data))
raw_label_tab <- dplyr::bind_rows(base::lapply(raw_results, function(x) x$label))
base::cat("Duplicated ID-wave rows in raw items:", base::sum(base::duplicated(HRS_Raw[, c("ID", "Wave")])), "\n")
# Merge the extracted data, summarize data availability and save the extracted dataset.
HRS_Ext <- HRS_Admin %>% dplyr::left_join(HRS_Core, by = c("ID", "Wave")) %>% dplyr::left_join(HRS_Raw, by = c("ID", "Wave")) %>% dplyr::arrange(ID, Wave) %>% dplyr::mutate(Data_Source = "HRS")
base::cat("Merged HRS_Ext:", base::dim(HRS_Ext), "| individuals:", base::length(base::unique(HRS_Ext$ID)), "\n")
wave_stats_function <- function(dat) {
  stat_vars <- base::setdiff(base::names(dat), c("ID", "Wave", "Data_Source"))
  dat %>% dplyr::filter(In_Wave == 1) %>% dplyr::group_by(Wave) %>% dplyr::summarise(Interviewed_n = dplyr::n(), dplyr::across(dplyr::all_of(stat_vars), ~ base::sum(!base::is.na(.x))), .groups = "drop") %>% tidyr::pivot_longer(cols = dplyr::all_of(stat_vars), names_to = "Variable", values_to = "Valid_n") %>% dplyr::mutate(Missing_pct = base::round((1 - Valid_n / Interviewed_n) * 100, 2)) %>% dplyr::select(Wave, Interviewed_n, Variable, Valid_n, Missing_pct) %>% dplyr::arrange(Variable, Wave)
}
wave_stats <- wave_stats_function(HRS_Ext)
count_tab <- function(x, item, wave) {
  t <- base::table(x, useNA = "ifany")
  base::data.frame(Item = item, Wave = wave, Category = base::ifelse(base::is.na(base::names(t)), "Missing", base::names(t)), N = base::as.numeric(t), row.names = NULL) %>% dplyr::mutate(Percent = base::round(N / base::sum(N) * 100, 1))
}
iw_label <- function(x) dplyr::case_when(x == 0 ~ "0 Not applicable", x == 1 ~ "1 Respondent, alive", x == 2 ~ "2 Respondent, died after interview", x == 3 ~ "3 Proxy interview, deceased", x == 4 ~ "4 Non-response, alive", x == 5 ~ "5 Non-response, died this wave", x == 6 ~ "6 Died in a previous wave", x == 7 ~ "7 Dropped from sample", TRUE ~ NA_character_)
crp_w8 <- HRS_Ext %>% dplyr::filter(Wave == 8) %>% dplyr::select(ID, CRP_W8 = CRP, Cystatin_W8 = Cystatin)
w9 <- HRS_Ext %>% dplyr::filter(Wave == 9, In_Wave == 1) %>% dplyr::left_join(crp_w8, by = "ID")
age_cut <- base::cut(w9$Age, breaks = c(-Inf, 50, 55, 60, 65, 70, 75, 80, 85, 90, Inf), right = FALSE, labels = c("<50", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", ">=90"))
age_6085 <- dplyr::case_when(w9$Age >= 60 & w9$Age <= 85 ~ "60-85 years", !base::is.na(w9$Age) ~ "Outside 60-85 years", TRUE ~ NA_character_)
proxy_lab <- dplyr::case_when(w9$Proxy == 0 ~ "Self", w9$Proxy == 1 ~ "Proxy", w9$Proxy == 2 ~ "Partial proxy", TRUE ~ NA_character_)
nh_lab <- dplyr::case_when(w9$Nursing_Home_Live == 0 ~ "No", w9$Nursing_Home_Live == 1 ~ "Yes", TRUE ~ NA_character_)
bio_lab <- dplyr::case_when(!base::is.na(w9$CRP) ~ "Measured at Wave 9", !base::is.na(w9$CRP_W8) ~ "Measured at Wave 8", TRUE ~ "No CRP")
sample_check <- dplyr::bind_rows(count_tab(age_cut, "Wave 9 age distribution", 9), count_tab(age_6085, "Wave 9 age 60-85 years", 9), count_tab(proxy_lab, "Wave 9 proxy interview", 9), count_tab(nh_lab, "Wave 9 nursing-home residence at interview", 9), count_tab(w9$Shingles, "Wave 9 cumulative shingles history", 9), count_tab(w9$Headache, "Wave 9 persistent headache", 9), count_tab(w9$Shingles_Vaccine_Ever, "Wave 9 shingles vaccination", 9), count_tab(bio_lab, "Wave of baseline CRP", 9), dplyr::bind_rows(base::lapply(10:13, function(w) count_tab(iw_label(HRS_Ext$IW_Status[HRS_Ext$Wave == w]), "Follow-up interview status of Wave 9 respondents", w))))
base::print(sample_check %>% dplyr::filter(Wave == 9), row.names = FALSE)
raw_check <- dplyr::bind_rows(
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Headache_Raw, Harmonized_Value = Headache, name = "N") %>% dplyr::mutate(Item = "Headache", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c147"), Harmonized_Variable = "Headache"),
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Shingles_Raw, Harmonized_Value = Shingles, name = "N") %>% dplyr::mutate(Item = "Shingles", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c240"), Harmonized_Variable = "Shingles"),
  HRS_Ext %>% dplyr::filter(In_Wave == 1, Wave %in% 9:13) %>% dplyr::count(Wave, Raw_Code = Shingles_Vaccine_Raw, Harmonized_Value = Shingles_Vaccine_Ever, name = "N") %>% dplyr::mutate(Item = "Shingles vaccine", Raw_Variable = base::paste0(raw_prefix[base::as.character(Wave)], "c246"), Harmonized_Variable = "Shingles_Vaccine_Ever")
) %>% dplyr::left_join(raw_label_tab, by = c("Wave", "Raw_Variable")) %>% dplyr::select(Item, Wave, Raw_Variable, Raw_Label, Harmonized_Variable, Raw_Code, Harmonized_Value, N) %>% dplyr::arrange(Item, Wave, Raw_Code, Harmonized_Value)
output_path <- base::file.path(output_dir, "HRS_extraction_checks.xlsx")
openxlsx::write.xlsx(base::list("Variables by wave" = wave_stats, "Sample checks" = sample_check, "Raw item checks" = raw_check), output_path, rowNames = FALSE)
base::cat(base::sprintf("\nExtraction checks saved to: %s\n", output_path))
data_path <- base::file.path(output_dir, "HRS_extracted_data.RData")
base::save(HRS_Ext, file = data_path)
base::cat(base::sprintf("Extracted data saved to: %s\n", data_path))
base::rm(list = c("HRS_Core", "HRS_Admin", "HRS_Raw", "raw_results", "crp_w8", "w9"))
invisible(base::gc())
base::cat("HRS_Ext: Waves 8-13 long-format data for Wave 9 respondents (one row per respondent-wave)\n")

# Stage 2: sequential eligibility criteria for the analytic cohort (age 60-85 years, self-respondent, community-dwelling, non-missing herpes zoster
# history and headache at Wave 9), comparison of included and excluded respondents, and follow-up status.
base::rm(list = base::ls())
library(dplyr)
library(tidyr)
library(openxlsx)
output_dir <- "."
base::load(base::file.path(output_dir, "HRS_extracted_data.RData"))
base::cat("HRS_Ext:", base::dim(HRS_Ext), "| individuals:", base::length(base::unique(HRS_Ext$ID)), "\n")
age_min <- 60
age_max <- 85
run_flow <- function(dat, rules, branch, start_label) {
  flow <- base::data.frame(Branch = branch, Step = 0L, Criterion = start_label, Excluded_n = NA_integer_, Remaining_n = base::nrow(dat))
  excl <- base::data.frame(ID = base::numeric(0), Excluded_Step = base::character(0))
  cur <- dat
  for(i in base::seq_along(rules)) {
    hit <- rules[[i]](cur) %in% TRUE
    excl <- dplyr::bind_rows(excl, base::data.frame(ID = cur$ID[hit], Excluded_Step = base::rep(base::names(rules)[i], base::sum(hit))))
    cur <- cur[!hit, , drop = FALSE]
    flow <- dplyr::bind_rows(flow, base::data.frame(Branch = branch, Step = i, Criterion = base::names(rules)[i], Excluded_n = base::sum(hit), Remaining_n = base::nrow(cur)))
  }
  base::list(data = cur, flow = flow, excluded = excl)
}
w9_all <- HRS_Ext %>% dplyr::filter(Wave == 9, In_Wave == 1)
cohort_rules <- base::list(
  "Age <60 or >85 years" = function(d) base::is.na(d$Age) | d$Age < age_min | d$Age > age_max,
  "Proxy interview" = function(d) !(d$Proxy %in% 0),
  "Nursing-home resident at interview" = function(d) d$Nursing_Home_Live %in% 1,
  "Missing herpes zoster history" = function(d) base::is.na(d$Shingles),
  "Missing headache" = function(d) base::is.na(d$Headache)
)
cohort_result <- run_flow(w9_all, cohort_rules, "Analytic cohort", "HRS Wave 9 (2008) respondents")
HRS_Final_Base <- cohort_result$data
base::print(cohort_result$flow, row.names = FALSE)
HRS_Final_Long <- HRS_Ext %>% dplyr::filter(ID %in% HRS_Final_Base$ID)
base::cat("Analytic cohort:", base::nrow(HRS_Final_Base), "| herpes zoster history at baseline:", base::sum(HRS_Final_Base$Shingles == 1), "\n")
# Single-trial eligibility at Wave 10; superseded by the nested target trials constructed in Stage 3.
w10 <- HRS_Final_Long %>% dplyr::filter(Wave == 10) %>% dplyr::select(ID, In_Wave_10 = In_Wave, IW_Status_10 = IW_Status, Shingles_10 = Shingles, Headache_10 = Headache, Vaccine_10 = Shingles_Vaccine_Ever)
tte_start <- HRS_Final_Base %>% dplyr::filter(Shingles == 0) %>% dplyr::left_join(w10, by = "ID")
tte_rules <- base::list(
  "Headache at Wave 9" = function(d) d$Headache %in% 1,
  "Shingles vaccination at Wave 9" = function(d) d$Shingles_Vaccine_Ever %in% 1,
  "Missing vaccination status at Wave 9" = function(d) base::is.na(d$Shingles_Vaccine_Ever),
  "Died before Wave 10" = function(d) !(d$In_Wave_10 %in% 1) & d$IW_Status_10 %in% c(5, 6),
  "Not interviewed at Wave 10" = function(d) !(d$In_Wave_10 %in% 1),
  "Missing herpes zoster, headache or vaccination status at Wave 10" = function(d) base::is.na(d$Shingles_10) | base::is.na(d$Headache_10) | base::is.na(d$Vaccine_10),
  "New-onset herpes zoster at Wave 10" = function(d) d$Shingles_10 %in% 1,
  "New headache at Wave 10" = function(d) d$Headache_10 %in% 1
)
tte_result <- run_flow(tte_start, tte_rules, "Target trial", "Analytic cohort without herpes zoster history at Wave 9")
TTE_Final <- tte_result$data %>% dplyr::mutate(Vaccinated = base::as.integer(Vaccine_10 == 1))
tte_flow <- dplyr::bind_rows(tte_result$flow, base::data.frame(Branch = "Target trial", Step = c(98L, 99L), Criterion = c("Group: newly vaccinated between Waves 9 and 10", "Group: unvaccinated at both waves"), Excluded_n = NA_integer_, Remaining_n = c(base::sum(TTE_Final$Vaccinated == 1), base::sum(TTE_Final$Vaccinated == 0))))
base::print(tte_flow, row.names = FALSE)
flow_all <- dplyr::bind_rows(cohort_result$flow, tte_flow)
# Comparison of included and excluded Wave 9 respondents.
smd_cat <- function(p1, p0) {
  if(base::length(p1) == 2) return(base::abs(p1[2] - p0[2]) / base::sqrt((p1[2] * (1 - p1[2]) + p0[2] * (1 - p0[2])) / 2))
  t1 <- p1[-1]
  t0 <- p0[-1]
  s <- -(base::outer(t1, t1) + base::outer(t0, t0)) / 2
  base::diag(s) <- (t1 * (1 - t1) + t0 * (1 - t0)) / 2
  d <- t1 - t0
  base::as.numeric(base::sqrt(base::t(d) %*% base::solve(s) %*% d))
}
cont_row <- function(x, g, lab) {
  x1 <- x[g == "Included"]
  x0 <- x[g == "Excluded"]
  f <- function(v) base::sprintf("%.0f (%.0f-%.0f)", stats::median(v, na.rm = TRUE), stats::quantile(v, 0.25, na.rm = TRUE), stats::quantile(v, 0.75, na.rm = TRUE))
  smd <- base::abs(base::mean(x1, na.rm = TRUE) - base::mean(x0, na.rm = TRUE)) / base::sqrt((stats::var(x1, na.rm = TRUE) + stats::var(x0, na.rm = TRUE)) / 2)
  base::data.frame(Characteristic = lab, Level = "Median (IQR)", Included = f(x1), Excluded = f(x0), Included_n_available = base::sum(!base::is.na(x1)), Excluded_n_available = base::sum(!base::is.na(x0)), P = stats::wilcox.test(x1, x0)$p.value, SMD = smd)
}
cat_rows <- function(x, g, lab) {
  ok <- !base::is.na(x)
  tab <- base::table(base::droplevels(base::factor(x[ok])), base::factor(g[ok], levels = c("Included", "Excluded")))
  pr1 <- tab[, "Included"] / base::sum(tab[, "Included"])
  pr0 <- tab[, "Excluded"] / base::sum(tab[, "Excluded"])
  k <- base::nrow(tab)
  base::data.frame(Characteristic = c(lab, base::rep("", k - 1)), Level = base::rownames(tab), Included = base::sprintf("%d (%.1f)", base::as.integer(tab[, "Included"]), pr1 * 100), Excluded = base::sprintf("%d (%.1f)", base::as.integer(tab[, "Excluded"]), pr0 * 100), Included_n_available = c(base::sum(tab[, "Included"]), base::rep(NA, k - 1)), Excluded_n_available = c(base::sum(tab[, "Excluded"]), base::rep(NA, k - 1)), P = c(stats::chisq.test(tab)$p.value, base::rep(NA, k - 1)), SMD = c(smd_cat(pr1, pr0), base::rep(NA, k - 1)))
}
cmp <- w9_all %>% dplyr::mutate(Group = base::ifelse(ID %in% HRS_Final_Base$ID, "Included", "Excluded"), Age_Group = base::cut(Age, breaks = c(-Inf, 60, 65, 75, 86, Inf), right = FALSE, labels = c("<60", "60-64", "65-74", "75-85", ">85")), Female_YN = base::ifelse(Gender == "Female", "Yes", "No"), NH_White = dplyr::case_when(Race_Ethnicity == 1 & Hispanic == 0 ~ "Yes", !base::is.na(Race_Ethnicity) & !base::is.na(Hispanic) ~ "No", TRUE ~ NA_character_), Upper_Secondary = base::ifelse(Education >= 1, "Yes", "No"), Married_YN = base::ifelse(Marital_Status == "Married", "Yes", "No"), Diabetes_YN = base::ifelse(Diabetes_Mellitus == 1, "Yes", "No"), Hypertension_YN = base::ifelse(Hypertension == 1, "Yes", "No"), Shingles_YN = base::ifelse(Shingles == 1, "Yes", "No"), Headache_YN = base::ifelse(Headache == 1, "Yes", "No"))
compare_tab <- dplyr::bind_rows(cont_row(cmp$Age, cmp$Group, "Age, years"), cat_rows(cmp$Age_Group, cmp$Group, "Age group, years"), cat_rows(cmp$Female_YN, cmp$Group, "Female"), cat_rows(cmp$NH_White, cmp$Group, "Non-Hispanic White"), cat_rows(cmp$Upper_Secondary, cmp$Group, "Upper secondary education or higher"), cat_rows(cmp$Married_YN, cmp$Group, "Married or partnered"), cat_rows(cmp$Diabetes_YN, cmp$Group, "Diabetes"), cat_rows(cmp$Hypertension_YN, cmp$Group, "Hypertension"), cat_rows(cmp$Shingles_YN, cmp$Group, "Herpes zoster history"), cat_rows(cmp$Headache_YN, cmp$Group, "Headache"), cont_row(cmp$CESD_8, cmp$Group, "Depressive symptoms (CESD-8)")) %>% dplyr::mutate(P = base::signif(P, 3), SMD = base::round(SMD, 3))
base::cat("Included:", base::sum(cmp$Group == "Included"), "| Excluded:", base::sum(cmp$Group == "Excluded"), "\n")
# Follow-up status at Waves 10-13 and missingness of baseline covariates; results are saved.
fu_long <- HRS_Final_Long %>% dplyr::filter(Wave %in% 10:13) %>% dplyr::left_join(HRS_Final_Base %>% dplyr::select(ID, HZ_Base = Shingles), by = "ID") %>% dplyr::mutate(FU_Status = dplyr::case_when(In_Wave == 1 ~ "Interviewed", IW_Status %in% c(5, 6) ~ "Dead", IW_Status %in% c(4, 7) ~ "Alive_not_interviewed", TRUE ~ "Other"))
fu_tab <- dplyr::bind_rows(fu_long %>% dplyr::mutate(Group = "All"), fu_long %>% dplyr::mutate(Group = base::ifelse(HZ_Base == 1, "Herpes zoster history at baseline", "No herpes zoster history at baseline"))) %>% dplyr::group_by(Group, Wave) %>% dplyr::summarise(Total = dplyr::n(), Interviewed = base::sum(FU_Status == "Interviewed"), Proxy_Interviews = base::sum(FU_Status == "Interviewed" & Proxy %in% c(1, 2)), Headache_Observed = base::sum(FU_Status == "Interviewed" & !base::is.na(Headache)), Shingles_Observed = base::sum(FU_Status == "Interviewed" & !base::is.na(Shingles)), Dead = base::sum(FU_Status == "Dead"), Alive_Not_Interviewed = base::sum(FU_Status == "Alive_not_interviewed"), Other = base::sum(FU_Status == "Other"), .groups = "drop") %>% dplyr::arrange(Group, Wave)
base::print(fu_tab %>% dplyr::filter(Group == "All"), row.names = FALSE)
cov_vars <- c("Age", "Gender", "Race_Ethnicity", "Hispanic", "Education", "Marital_Status", "Residence", "BMI", "Smoking_Current", "Drinking", "Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "Pain_Frequency", "Pain_Level", "Pain_Interference", "Back_Pain", "Dizziness", "Fatigue", "Sleep_Well_Rested", "Sleep_Medication", "CESD_8", "Cognition_27", "ADL_Bathing", "ADL_Eating", "ADL_Dressing", "Shingles_Vaccine_Ever", "Flu_Shot_2Y", "Cholesterol_Test_2Y")
miss_tab <- base::data.frame(Variable = cov_vars, Missing_n = base::sapply(cov_vars, function(v) if(v %in% base::names(HRS_Final_Base)) base::sum(base::is.na(HRS_Final_Base[[v]])) else NA_integer_), row.names = NULL) %>% dplyr::mutate(Missing_pct = base::round(Missing_n / base::nrow(HRS_Final_Base) * 100, 2))
base::print(miss_tab, row.names = FALSE)
output_path <- base::file.path(output_dir, "HRS_eligibility_checks.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Eligibility flow")
openxlsx::writeData(wb, "Eligibility flow", flow_all)
openxlsx::addWorksheet(wb, "Included vs excluded")
openxlsx::writeData(wb, "Included vs excluded", compare_tab)
openxlsx::addWorksheet(wb, "Follow-up and missingness")
openxlsx::writeData(wb, "Follow-up and missingness", fu_tab, startRow = 1)
openxlsx::writeData(wb, "Follow-up and missingness", miss_tab, startRow = base::nrow(fu_tab) + 4)
openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
base::cat(base::sprintf("\nEligibility checks saved to: %s\n", output_path))
data_path <- base::file.path(output_dir, "HRS_eligibility_data.RData")
base::save(HRS_Final_Base, HRS_Final_Long, TTE_Final, flow_all, file = data_path)
base::cat(base::sprintf("Eligibility data saved to: %s\n", data_path))
base::cat("HRS_Final_Base: analytic cohort at Wave 9 (one row per participant); HRS_Final_Long: Waves 8-13 long format; TTE_Final: single-trial eligible participants at Wave 10\n")

# Stage 3: coding of baseline variables, single imputation of missing baseline covariates by chained equations, follow-up variables,
# 2012 mediators, biomarkers, herpes zoster nodes and nested target trial data. The output HRS_analysis_data.RData is used in Parts 1-4.
base::rm(list = base::ls())
library(dplyr)
library(tidyr)
library(mice)
output_dir <- "."
base::load(base::file.path(output_dir, "HRS_eligibility_data.RData"))
base::cat("HRS_Final_Base:", base::dim(HRS_Final_Base), "| HRS_Final_Long:", base::dim(HRS_Final_Long), "\n")
pain_sev <- function(freq, lev) dplyr::case_when(freq %in% 0 ~ 0, lev %in% 1:3 ~ lev, lev %in% 0 ~ 0, TRUE ~ NA_real_)
pain_int <- function(freq, sev, int) dplyr::case_when(freq %in% 0 ~ 0, sev %in% 0 ~ 0, int %in% c(0, 1) ~ int, TRUE ~ NA_real_)
run_flow <- function(dat, rules, branch, start_label) {
  flow <- base::data.frame(Branch = branch, Step = 0L, Criterion = start_label, Excluded_n = NA_integer_, Remaining_n = base::nrow(dat))
  cur <- dat
  for(i in base::seq_along(rules)) {
    hit <- rules[[i]](cur) %in% TRUE
    cur <- cur[!hit, , drop = FALSE]
    flow <- dplyr::bind_rows(flow, base::data.frame(Branch = branch, Step = i, Criterion = base::names(rules)[i], Excluded_n = base::sum(hit), Remaining_n = base::nrow(cur)))
  }
  base::list(data = cur, flow = flow)
}
base::print(base::table(Pain_Frequency = HRS_Final_Base$Pain_Frequency, Pain_Level = HRS_Final_Base$Pain_Level, useNA = "ifany"))
base9 <- HRS_Final_Base %>% dplyr::transmute(ID, Age, Age_End, Female = base::as.integer(Gender == "Female"), Race4 = dplyr::case_when(Hispanic == 1 ~ "Hispanic", Hispanic == 0 & Race_Ethnicity == 1 ~ "White", Hispanic == 0 & Race_Ethnicity == 2 ~ "Black", Hispanic == 0 & Race_Ethnicity == 3 ~ "Other", TRUE ~ NA_character_), Education = dplyr::case_when(Education == 0 ~ "Low", Education == 1 ~ "Medium", Education == 2 ~ "High", TRUE ~ NA_character_), Marital = Marital_Status, Residence, BMI, Smoking_Current, Drinking, Hypertension, Diabetes_Mellitus, Heart_Disease, Cancer, Chronic_Lung_Disease, Shingles_9 = Shingles, Headache_9 = Headache, Pain_Frequency, Pain_Severity = pain_sev(Pain_Frequency, Pain_Level), Pain_Interference = pain_int(Pain_Frequency, pain_sev(Pain_Frequency, Pain_Level), Pain_Interference), Back_Pain, Dizziness, Fatigue, Sleep_Rested = Sleep_Well_Rested, Sleep_Medication, CESD_8, Cognition_27, ADL_Score = ADL_Bathing + ADL_Eating + ADL_Dressing, Vaccine_9 = Shingles_Vaccine_Ever, Flu_Shot_9 = Flu_Shot_2Y, Chol_Test_9 = Cholesterol_Test_2Y, CRP_9 = CRP, Cystatin_9 = Cystatin, Proxy_9 = Proxy, Weight_Resp_9 = Weight_Resp, Weight_Combined_9 = Weight_Combined, Death_Status, Death_Year, Death_Month)
# Single imputation (mice, m = 1, 10 iterations, seed 20261202) of missing baseline covariates; outcomes, exposure, vaccination and biomarkers are not imputed.
imp_vars <- c("Race4", "Education", "Marital", "Residence", "BMI", "Smoking_Current", "Drinking", "Pain_Severity", "Pain_Interference", "Back_Pain", "Fatigue", "Sleep_Rested", "CESD_8", "ADL_Score")
pred_only <- c("Age", "Female", "Shingles_9", "Headache_9", "Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "Dizziness", "Sleep_Medication", "Cognition_27")
base9$Imputed_Any <- base::as.integer(base::rowSums(base::is.na(base9[, imp_vars])) > 0)
base::print(base::sapply(imp_vars, function(v) base::sum(base::is.na(base9[[v]]))))
imp_dat <- base9 %>% dplyr::select(ID, dplyr::all_of(pred_only), dplyr::all_of(imp_vars)) %>% dplyr::mutate(Race4 = base::factor(Race4, levels = c("White", "Black", "Hispanic", "Other")), Education = base::factor(Education, levels = c("Low", "Medium", "High")), Marital = base::factor(Marital), Residence = base::factor(Residence), Smoking_Current = base::factor(Smoking_Current), Drinking = base::factor(Drinking), Pain_Severity = base::factor(Pain_Severity, levels = 0:3, ordered = TRUE), Pain_Interference = base::factor(Pain_Interference), Back_Pain = base::factor(Back_Pain), Fatigue = base::factor(Fatigue), Sleep_Rested = base::factor(Sleep_Rested, levels = 1:3, ordered = TRUE))
meth <- mice::make.method(imp_dat)
meth["ID"] <- ""
pred <- mice::make.predictorMatrix(imp_dat)
pred[, "ID"] <- 0
imp <- mice::mice(imp_dat, m = 1, maxit = 10, method = meth, predictorMatrix = pred, seed = 20261202, printFlag = FALSE)
imp_done <- mice::complete(imp, 1)
to_num <- function(x) base::as.numeric(base::as.character(x))
base9_imp <- base9 %>% dplyr::select(-dplyr::all_of(imp_vars)) %>% dplyr::left_join(imp_done %>% dplyr::select(ID, dplyr::all_of(imp_vars)) %>% dplyr::mutate(Race4 = base::as.character(Race4), Education = base::as.character(Education), Marital = base::as.character(Marital), Residence = base::as.character(Residence), Smoking_Current = to_num(Smoking_Current), Drinking = to_num(Drinking), Pain_Severity = to_num(Pain_Severity), Pain_Interference = to_num(Pain_Interference), Back_Pain = to_num(Back_Pain), Fatigue = to_num(Fatigue), Sleep_Rested = to_num(Sleep_Rested)), by = "ID") %>% dplyr::mutate(Pain_Frequency = base::as.numeric(Pain_Severity > 0), Pain_Interference = base::ifelse(Pain_Severity == 0, 0, Pain_Interference))
base::cat("Missing covariates after imputation:", base::sum(base::is.na(base9_imp[, imp_vars])), "| participants with imputed covariates:", base::sum(base9_imp$Imputed_Any), "\n")
base9_imp <- base9_imp %>% dplyr::mutate(Age_Group3 = base::cut(Age, breaks = c(-Inf, 65, 75, Inf), right = FALSE, labels = c("<65", "65-74", ">=75")), Age_75 = base::as.integer(Age >= 75), BMI_Cat = base::cut(BMI, breaks = c(-Inf, 25, 30, Inf), right = FALSE, labels = c("<25.0", "25.0-29.9", ">=30.0")))
# Follow-up variables for Waves 10-13, persistent headache at Waves 11 and 13, 2012 mediators and biomarkers.
fu_general <- HRS_Final_Long %>% dplyr::filter(Wave %in% 10:13) %>% dplyr::select(ID, Wave, In_Wave, IW_Status, Proxy, Age, Shingles, Vaccine = Shingles_Vaccine_Ever, Flu_Shot = Flu_Shot_2Y, Fall_YN, Fall_Injury, Weight_Resp) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = c(In_Wave, IW_Status, Proxy, Age, Shingles, Vaccine, Flu_Shot, Fall_YN, Fall_Injury, Weight_Resp), names_sep = "_")
fu_headache <- HRS_Final_Long %>% dplyr::filter(Wave %in% c(11, 13)) %>% dplyr::select(ID, Wave, Headache) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = Headache, names_prefix = "Headache_")
med11 <- HRS_Final_Long %>% dplyr::filter(Wave == 11) %>% dplyr::transmute(ID, Pain_Frequency_11 = Pain_Frequency, Pain_Severity_11 = pain_sev(Pain_Frequency, Pain_Level), Pain_Interference_11 = pain_int(Pain_Frequency, pain_sev(Pain_Frequency, Pain_Level), Pain_Interference), Back_Pain_11 = Back_Pain, Dizziness_11 = Dizziness, Fatigue_11 = Fatigue, Sleep_Rested_11 = Sleep_Well_Rested, Sleep_Medication_11 = Sleep_Medication, CESD_8_11 = CESD_8, Cognition_27_11 = Cognition_27, ADL_Score_11 = ADL_Bathing + ADL_Eating + ADL_Dressing)
bio <- HRS_Final_Long %>% dplyr::filter(Wave %in% c(8, 10, 11)) %>% dplyr::select(ID, Wave, CRP, Cystatin) %>% tidyr::pivot_wider(id_cols = ID, names_from = Wave, values_from = c(CRP, Cystatin), names_sep = "_")
# Exposure, outcome, herpes zoster nodes for the panel models and follow-up status.
HRS_Analysis <- base9_imp %>% dplyr::left_join(fu_general, by = "ID") %>% dplyr::left_join(fu_headache, by = "ID") %>% dplyr::left_join(med11, by = "ID") %>% dplyr::left_join(bio, by = "ID") %>% dplyr::mutate(CRP_Base = dplyr::coalesce(CRP_9, CRP_8), Cystatin_Base = dplyr::coalesce(Cystatin_9, Cystatin_8), Bio_Base_Wave = dplyr::case_when(!base::is.na(CRP_9) ~ 9, !base::is.na(CRP_8) ~ 8, TRUE ~ NA_real_), CRP_Med = dplyr::coalesce(CRP_10, CRP_11), Cystatin_Med = dplyr::coalesce(Cystatin_10, Cystatin_11), Bio_Med_Wave = dplyr::case_when(!base::is.na(CRP_10) ~ 10, !base::is.na(CRP_11) ~ 11, TRUE ~ NA_real_))
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(HZ_Cum_11 = dplyr::case_when(Shingles_9 == 1 | Shingles_10 %in% 1 | Shingles_11 %in% 1 ~ 1, Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_New_9_11 = dplyr::case_when(Shingles_9 == 1 ~ 0, Shingles_10 %in% 1 | Shingles_11 %in% 1 ~ 1, Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_New_11_13 = dplyr::case_when(HZ_Cum_11 %in% 1 ~ 0, Shingles_12 %in% 1 | Shingles_13 %in% 1 ~ 1, HZ_Cum_11 %in% 0 & Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_))
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(HZ_Inc_10 = dplyr::case_when(Shingles_9 == 0 & Shingles_10 %in% 1 ~ 1, Shingles_9 == 0 & Shingles_10 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_11 = dplyr::case_when(Shingles_10 %in% 0 & Shingles_11 %in% 1 ~ 1, Shingles_10 %in% 0 & Shingles_11 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_12 = dplyr::case_when(Shingles_11 %in% 0 & Shingles_12 %in% 1 ~ 1, Shingles_11 %in% 0 & Shingles_12 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Inc_13 = dplyr::case_when(Shingles_12 %in% 0 & Shingles_13 %in% 1 ~ 1, Shingles_12 %in% 0 & Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_))
HRS_Analysis <- HRS_Analysis %>% dplyr::mutate(Status_10 = dplyr::case_when(In_Wave_10 %in% 1 ~ "Interviewed", IW_Status_10 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_11 = dplyr::case_when(In_Wave_11 %in% 1 ~ "Interviewed", IW_Status_11 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_12 = dplyr::case_when(In_Wave_12 %in% 1 ~ "Interviewed", IW_Status_12 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"), Status_13 = dplyr::case_when(In_Wave_13 %in% 1 ~ "Interviewed", IW_Status_13 %in% c(5, 6) ~ "Dead", TRUE ~ "Alive_NR"))
base::cat("HRS_Analysis:", base::dim(HRS_Analysis), "| duplicated IDs:", base::sum(base::duplicated(HRS_Analysis$ID)), "\n")
# Nested target trials with time zero at Waves 10, 11 and 12, eligibility criteria and outcomes.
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
  res <- run_flow(d, rules, base::paste0("Nested trial (time zero Wave ", k, ")"), "Analytic cohort")
  e <- res$data
  later <- (k + 1):13
  ha_w <- base::intersect(c(11, 13), later)
  m_hz <- base::as.matrix(e[, base::paste0("Shingles_", later), drop = FALSE])
  m_ha <- base::as.matrix(e[, base::paste0("Headache_", ha_w), drop = FALSE])
  m_fall <- base::as.matrix(e[, base::paste0("Fall_YN_", later), drop = FALSE])
  any1 <- function(m) base::apply(m, 1, function(r) base::any(r %in% 1))
  anyobs <- function(m) base::apply(m, 1, function(r) base::any(!base::is.na(r)))
  out <- base::data.frame(ID = e$ID, Trial = k, Vaccinated = base::as.integer(e$Vac_T0 == 1), Age_T0 = e[[base::paste0("Age_", k)]], Flu_T0 = e[[base::paste0("Flu_Shot_", k)]], HZ_Event = dplyr::case_when(any1(m_hz) ~ 1, e$Shingles_13 %in% 0 ~ 0, TRUE ~ NA_real_), HZ_Event_Obs = dplyr::case_when(any1(m_hz) ~ 1, anyobs(m_hz) ~ 0, TRUE ~ NA_real_), HA_Event = dplyr::case_when(any1(m_ha) ~ 1, e$Headache_13 %in% 0 ~ 0, TRUE ~ NA_real_), HA_Event_Obs = dplyr::case_when(any1(m_ha) ~ 1, anyobs(m_ha) ~ 0, TRUE ~ NA_real_), Fall_Event_Obs = dplyr::case_when(any1(m_fall) ~ 1, anyobs(m_fall) ~ 0, TRUE ~ NA_real_))
  base::list(data = out, flow = res$flow)
}
trial_list <- base::lapply(10:12, build_trial)
TTE_Nested <- dplyr::bind_rows(base::lapply(trial_list, function(x) x$data))
TTE_Flow <- dplyr::bind_rows(base::lapply(trial_list, function(x) x$flow))
base::print(TTE_Flow, row.names = FALSE)
# Checks and saving of the analysis dataset.
base::cat("Headache Wave 9:", base::sum(HRS_Analysis$Headache_9 == 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_9)), "| Wave 11:", base::sum(HRS_Analysis$Headache_11 %in% 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_11)), "| Wave 13:", base::sum(HRS_Analysis$Headache_13 %in% 1), "/", base::sum(!base::is.na(HRS_Analysis$Headache_13)), "\n")
for(v in c("HZ_Inc_10", "HZ_Inc_11", "HZ_Inc_12", "HZ_Inc_13", "HZ_New_9_11", "HZ_New_11_13")) base::cat(v, ": events", base::sum(HRS_Analysis[[v]] %in% 1), "/ denominator", base::sum(!base::is.na(HRS_Analysis[[v]])), "\n")
base::cat("Baseline CRP available:", base::sum(!base::is.na(HRS_Analysis$CRP_Base)), "| mediator CRP available (Wave 10 or 11):", base::sum(!base::is.na(HRS_Analysis$CRP_Med)), "| mediator cystatin C available:", base::sum(!base::is.na(HRS_Analysis$Cystatin_Med)), "\n")
tte_sum <- TTE_Nested %>% dplyr::group_by(Trial, Vaccinated) %>% dplyr::summarise(N = dplyr::n(), HZ_Events = base::sum(HZ_Event_Obs %in% 1), HZ_Observed = base::sum(!base::is.na(HZ_Event_Obs)), Headache_Events = base::sum(HA_Event_Obs %in% 1), Headache_Observed = base::sum(!base::is.na(HA_Event_Obs)), .groups = "drop")
base::print(tte_sum, n = Inf)
data_path <- base::file.path(output_dir, "HRS_analysis_data.RData")
base::save(HRS_Analysis, TTE_Nested, TTE_Flow, file = data_path)
base::cat(base::sprintf("Analysis dataset saved to: %s\n", data_path))
base::cat("HRS_Analysis: one row per participant (imputed Wave 9 baseline, Waves 10-13 follow-up, mediators, biomarkers, herpes zoster nodes and follow-up status)\n")
base::cat("TTE_Nested: one row per participant-trial (Trial = 10/11/12); baseline covariates are merged from HRS_Analysis by ID\n")
