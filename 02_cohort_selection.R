# 02_cohort_selection.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Applies the eligibility criteria to Wave 9 respondents and records the selection log.
# Input: output/data/01_HRS_extracted.RData
# Output: output/data/02_HRS_cohort.RData, output/data/02_HRS_cohort_selection_checks.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
library(tidyr)
library(openxlsx)
# Output folder for intermediate datasets and check files (paths are relative to the repository root)
output_dir <- base::file.path("output", "data")
# Load the extracted data
base::load(base::file.path(output_dir, "01_HRS_extracted.RData"))
base::cat("HRS_Ext:", base::dim(HRS_Ext), "| Participants:", base::length(base::unique(HRS_Ext$ID)), "\n")
## Cohort selection ----
# Age range (60-85 years; set age_max to Inf to remove the upper limit)
age_min <- 60
age_max <- 85
# Sequential exclusion helper (criteria are applied in order; each participant is counted under the first criterion met)
run_flow <- function(dat, rules, branch, start_label) {
  flow <- base::data.frame(Branch = branch, Step = 0L, Criterion = start_label, Excluded = NA_integer_, Remaining = base::nrow(dat))
  excl <- base::data.frame(ID = base::numeric(0), Exclusion_Step = base::character(0))
  cur <- dat
  for(i in base::seq_along(rules)) {
    hit <- rules[[i]](cur) %in% TRUE
    excl <- dplyr::bind_rows(excl, base::data.frame(ID = cur$ID[hit], Exclusion_Step = base::rep(base::names(rules)[i], base::sum(hit))))
    cur <- cur[!hit, , drop = FALSE]
    flow <- dplyr::bind_rows(flow, base::data.frame(Branch = branch, Step = i, Criterion = base::names(rules)[i], Excluded = base::sum(hit), Remaining = base::nrow(cur)))
  }
  base::list(data = cur, flow = flow, excluded = excl)
}
## Analytic cohort ----
# All Wave 9 (2008) respondents
w9_all <- HRS_Ext %>% dplyr::filter(Wave == 9, In_Wave == 1)
# Exclusion criteria (age at the start of the interview, as in Supplementary Table S2)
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
# Wave 8-13 long-format data of the analytic cohort (completion of follow-up not required)
HRS_Final_Long <- HRS_Ext %>% dplyr::filter(ID %in% HRS_Final_Base$ID)
base::cat("Analytic cohort:", base::nrow(HRS_Final_Base), "| with herpes zoster history at baseline:", base::sum(HRS_Final_Base$Shingles == 1), "\n")
## Single-trial eligibility screen (superseded by the nested trials built in 03_analysis_dataset.R; retained for the selection log) ----
# Key Wave 10 variables
w10 <- HRS_Final_Long %>% dplyr::filter(Wave == 10) %>% dplyr::select(ID, In_Wave_10 = In_Wave, IW_Status_10 = IW_Status, Shingles_10 = Shingles, Headache_10 = Headache, Vaccine_10 = Shingles_Vaccine_Ever)
# Start from cohort members without herpes zoster history at Wave 9
tte_start <- HRS_Final_Base %>% dplyr::filter(Shingles == 0) %>% dplyr::left_join(w10, by = "ID")
tte_rules <- base::list(
  "Headache at Wave 9" = function(d) d$Headache %in% 1,
  "Vaccinated against shingles at Wave 9" = function(d) d$Shingles_Vaccine_Ever %in% 1,
  "Missing vaccination status at Wave 9" = function(d) base::is.na(d$Shingles_Vaccine_Ever),
  "Died before Wave 10" = function(d) !(d$In_Wave_10 %in% 1) & d$IW_Status_10 %in% c(5, 6),
  "Not interviewed at Wave 10" = function(d) !(d$In_Wave_10 %in% 1),
  "Missing herpes zoster, headache, or vaccination status at Wave 10" = function(d) base::is.na(d$Shingles_10) | base::is.na(d$Headache_10) | base::is.na(d$Vaccine_10),
  "New-onset herpes zoster at Wave 10" = function(d) d$Shingles_10 %in% 1,
  "New headache at Wave 10" = function(d) d$Headache_10 %in% 1
)
tte_result <- run_flow(tte_start, tte_rules, "Single-trial screen", "Cohort members without herpes zoster history at Wave 9")
# Eligible participants at time zero (Wave 10) grouped by new vaccination between Waves 9 and 10
TTE_Final <- tte_result$data %>% dplyr::mutate(Vaccinated = base::as.integer(Vaccine_10 == 1))
tte_flow <- dplyr::bind_rows(tte_result$flow, base::data.frame(Branch = "Single-trial screen", Step = c(98L, 99L), Criterion = c("Group: newly vaccinated between Waves 9 and 10", "Group: unvaccinated at both waves"), Excluded = NA_integer_, Remaining = c(base::sum(TTE_Final$Vaccinated == 1), base::sum(TTE_Final$Vaccinated == 0))))
base::print(tte_flow, row.names = FALSE)
flow_all <- dplyr::bind_rows(cohort_result$flow, tte_flow)
## Included versus excluded Wave 9 respondents ----
# Standardized mean difference for categorical variables (binary: direct formula; multi-category: Yang and Dalton method)
smd_cat <- function(p1, p0) {
  if(base::length(p1) == 2) return(base::abs(p1[2] - p0[2]) / base::sqrt((p1[2] * (1 - p1[2]) + p0[2] * (1 - p0[2])) / 2))
  t1 <- p1[-1]
  t0 <- p0[-1]
  s <- -(base::outer(t1, t1) + base::outer(t0, t0)) / 2
  base::diag(s) <- (t1 * (1 - t1) + t0 * (1 - t0)) / 2
  d <- t1 - t0
  base::as.numeric(base::sqrt(base::t(d) %*% base::solve(s) %*% d))
}
# Continuous variables: median (interquartile range) and Wilcoxon rank-sum test
cont_row <- function(x, g, lab) {
  x1 <- x[g == "Included"]
  x0 <- x[g == "Excluded"]
  f <- function(v) base::sprintf("%.0f (%.0f-%.0f)", stats::median(v, na.rm = TRUE), stats::quantile(v, 0.25, na.rm = TRUE), stats::quantile(v, 0.75, na.rm = TRUE))
  smd <- base::abs(base::mean(x1, na.rm = TRUE) - base::mean(x0, na.rm = TRUE)) / base::sqrt((stats::var(x1, na.rm = TRUE) + stats::var(x0, na.rm = TRUE)) / 2)
  base::data.frame(Characteristic = lab, Category = "Median (IQR)", Included = f(x1), Excluded = f(x0), N_Included = base::sum(!base::is.na(x1)), N_Excluded = base::sum(!base::is.na(x0)), P_Value = stats::wilcox.test(x1, x0)$p.value, SMD = smd)
}
# Categorical variables: n (%) and chi-square test
cat_rows <- function(x, g, lab) {
  ok <- !base::is.na(x)
  tab <- base::table(base::droplevels(base::factor(x[ok])), base::factor(g[ok], levels = c("Included", "Excluded")))
  pr1 <- tab[, "Included"] / base::sum(tab[, "Included"])
  pr0 <- tab[, "Excluded"] / base::sum(tab[, "Excluded"])
  k <- base::nrow(tab)
  base::data.frame(Characteristic = c(lab, base::rep("", k - 1)), Category = base::rownames(tab), Included = base::sprintf("%d (%.1f)", base::as.integer(tab[, "Included"]), pr1 * 100), Excluded = base::sprintf("%d (%.1f)", base::as.integer(tab[, "Excluded"]), pr0 * 100), N_Included = c(base::sum(tab[, "Included"]), base::rep(NA, k - 1)), N_Excluded = c(base::sum(tab[, "Excluded"]), base::rep(NA, k - 1)), P_Value = c(stats::chisq.test(tab)$p.value, base::rep(NA, k - 1)), SMD = c(smd_cat(pr1, pr0), base::rep(NA, k - 1)))
}
# All Wave 9 respondents (included = analytic cohort; excluded = excluded at any step)
cmp <- w9_all %>% dplyr::mutate(Group = base::ifelse(ID %in% HRS_Final_Base$ID, "Included", "Excluded"), Age_Group = base::cut(Age, breaks = c(-Inf, 60, 65, 75, 86, Inf), right = FALSE, labels = c("<60", "60-64", "65-74", "75-85", ">85")), Female = base::ifelse(Gender == "Female", "Yes", "No"), NH_White = dplyr::case_when(Race_Ethnicity == 1 & Hispanic == 0 ~ "Yes", !base::is.na(Race_Ethnicity) & !base::is.na(Hispanic) ~ "No", TRUE ~ NA_character_), Upper_Secondary_Plus = base::ifelse(Education >= 1, "Yes", "No"), Married_Partnered = base::ifelse(Marital_Status == "Married", "Yes", "No"), Diabetes_YN = base::ifelse(Diabetes_Mellitus == 1, "Yes", "No"), Hypertension_YN = base::ifelse(Hypertension == 1, "Yes", "No"), HZ_History_YN = base::ifelse(Shingles == 1, "Yes", "No"), Headache_YN = base::ifelse(Headache == 1, "Yes", "No"))
compare_tab <- dplyr::bind_rows(cont_row(cmp$Age, cmp$Group, "Age, years"), cat_rows(cmp$Age_Group, cmp$Group, "Age group, years"), cat_rows(cmp$Female, cmp$Group, "Female"), cat_rows(cmp$NH_White, cmp$Group, "Non-Hispanic White"), cat_rows(cmp$Upper_Secondary_Plus, cmp$Group, "Upper secondary education or higher"), cat_rows(cmp$Married_Partnered, cmp$Group, "Married or partnered"), cat_rows(cmp$Diabetes_YN, cmp$Group, "Diabetes"), cat_rows(cmp$Hypertension_YN, cmp$Group, "Hypertension"), cat_rows(cmp$HZ_History_YN, cmp$Group, "Herpes zoster history"), cat_rows(cmp$Headache_YN, cmp$Group, "Headache"), cont_row(cmp$CESD_8, cmp$Group, "Depressive symptoms (CESD-8)")) %>% dplyr::mutate(P_Value = base::signif(P_Value, 3), SMD = base::round(SMD, 3))
base::cat("Included:", base::sum(cmp$Group == "Included"), "| excluded:", base::sum(cmp$Group == "Excluded"), "\n")
## Follow-up status and missing baseline covariates ----
# Follow-up status at Waves 10-13 (interviews include proxy interviews; deaths are cumulative)
fu_long <- HRS_Final_Long %>% dplyr::filter(Wave %in% 10:13) %>% dplyr::left_join(HRS_Final_Base %>% dplyr::select(ID, HZ_Base = Shingles), by = "ID") %>% dplyr::mutate(FU_Status = dplyr::case_when(In_Wave == 1 ~ "Interviewed", IW_Status %in% c(5, 6) ~ "Dead", IW_Status %in% c(4, 7) ~ "Alive, not interviewed", TRUE ~ "Other"))
fu_tab <- dplyr::bind_rows(fu_long %>% dplyr::mutate(Stratum = "All"), fu_long %>% dplyr::mutate(Stratum = base::ifelse(HZ_Base == 1, "HZ history at baseline", "No HZ history at baseline"))) %>% dplyr::group_by(Stratum, Wave) %>% dplyr::summarise(Total = dplyr::n(), Interviewed = base::sum(FU_Status == "Interviewed"), Proxy = base::sum(FU_Status == "Interviewed" & Proxy %in% c(1, 2)), Headache_Observed = base::sum(FU_Status == "Interviewed" & !base::is.na(Headache)), HZ_Observed = base::sum(FU_Status == "Interviewed" & !base::is.na(Shingles)), Dead = base::sum(FU_Status == "Dead"), Alive_Not_Interviewed = base::sum(FU_Status == "Alive, not interviewed"), Other = base::sum(FU_Status == "Other"), .groups = "drop") %>% dplyr::arrange(Stratum, Wave)
base::print(fu_tab %>% dplyr::filter(Stratum == "All"), row.names = FALSE)
# Missing baseline covariates (pain interference is asked only of participants often troubled with pain; this structural missingness is coded as no in 03_analysis_dataset.R)
cov_vars <- c("Age", "Gender", "Race_Ethnicity", "Hispanic", "Education", "Marital_Status", "Residence", "BMI", "Smoking_Current", "Drinking", "Hypertension", "Diabetes_Mellitus", "Heart_Disease", "Cancer", "Chronic_Lung_Disease", "Pain_Frequency", "Pain_Level", "Pain_Interference", "Back_Pain", "Dizziness", "Fatigue", "Sleep_Well_Rested", "Sleep_Medication", "CESD_8", "Cognition_27", "ADL_Bathing", "ADL_Eating", "ADL_Dressing", "Shingles_Vaccine_Ever", "Flu_Shot_2Y", "Cholesterol_Test_2Y")
miss_tab <- base::data.frame(Variable = cov_vars, N_Missing = base::sapply(cov_vars, function(v) if(v %in% base::names(HRS_Final_Base)) base::sum(base::is.na(HRS_Final_Base[[v]])) else NA_integer_), row.names = NULL) %>% dplyr::mutate(Missing_Pct = base::round(N_Missing / base::nrow(HRS_Final_Base) * 100, 2))
base::print(miss_tab, row.names = FALSE)
## Save the cohort selection results ----
output_path <- base::file.path(output_dir, "02_HRS_cohort_selection_checks.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Selection flow")
openxlsx::writeData(wb, "Selection flow", flow_all)
openxlsx::addWorksheet(wb, "Included vs excluded")
openxlsx::writeData(wb, "Included vs excluded", compare_tab)
openxlsx::addWorksheet(wb, "Follow-up and missing data")
openxlsx::writeData(wb, "Follow-up and missing data", fu_tab, startRow = 1)
openxlsx::writeData(wb, "Follow-up and missing data", miss_tab, startRow = base::nrow(fu_tab) + 4)
openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
base::cat(base::sprintf("\nCohort selection checks saved to: %s\n", output_path))
data_path <- base::file.path(output_dir, "02_HRS_cohort.RData")
base::save(HRS_Final_Base, HRS_Final_Long, TTE_Final, flow_all, file = data_path)
base::cat(base::sprintf("Cohort selection data saved to: %s\n", data_path))
base::cat("HRS_Final_Base: Wave 9 baseline of the analytic cohort (one row per participant); HRS_Final_Long: Wave 8-13 long-format data of the cohort; TTE_Final: single-trial screen (Vaccinated = 1 for new vaccination between Waves 9 and 10)\n")
