# 04_cohort_description.R
# Herpes zoster and persistent headache in older adults: Health and Retirement Study, 2008-2016
# Study population and baseline characteristics.
# Input: output/data/01_HRS_extracted.RData, 02_HRS_cohort.RData, 03_HRS_analysis_dataset.RData
# Output (output/results): Figure 1.xlsx (flow diagram data), Table 1, Supplementary Tables S1-S7, Check_C147_item_administration.xlsx
# Run from the repository root (see README and run_all.R).
# Clear the workspace
base::rm(list = base::ls())
# Load required packages
library(dplyr)
library(tidyr)
library(openxlsx)
library(flextable)
library(officer)
# Input folder with the datasets created by scripts 01-03 (paths are relative to the repository root)
input_dir <- base::file.path("output", "data")
# Output folder for tables, figures, and check files
output_dir <- base::file.path("output", "results")
if(!base::dir.exists(output_dir)) base::dir.create(output_dir, recursive = TRUE)
# Extracted data (all Wave 9 respondents; age distribution, included versus excluded respondents, and the raw C147 item)
base::load(base::file.path(input_dir, "01_HRS_extracted.RData"))
# Cohort selection data (only the selection log flow_all is used)
base::load(base::file.path(input_dir, "02_HRS_cohort.RData"))
# Analysis dataset
base::load(base::file.path(input_dir, "03_HRS_analysis_dataset.RData"))
# Remove objects not used here (the single-trial screen is superseded by the nested trials)
base::rm(HRS_Final_Base, HRS_Final_Long, TTE_Final)
## Helper functions ----
# P value format (<0.001, otherwise three decimals)
fmt_p <- function(p) base::ifelse(base::is.na(p), "", base::ifelse(p < 0.001, "<0.001", base::sprintf("%.3f", p)))
# Thousands separator
fmt_n <- function(x) base::format(x, big.mark = ",", trim = TRUE)
# Standardized mean difference for continuous variables
smd_cont <- function(a, b) base::abs(base::mean(a, na.rm = TRUE) - base::mean(b, na.rm = TRUE)) / base::sqrt((stats::var(a, na.rm = TRUE) + stats::var(b, na.rm = TRUE)) / 2)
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
# Continuous variable rows (median [IQR]; Wilcoxon rank-sum test for two groups and Kruskal-Wallis test for more; SMD of each group versus the reference group)
desc_cont <- function(x, g, levs, label, digits = 1, show_n = FALSE) {
  fmt <- base::paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]")
  vals <- base::sapply(levs, function(l) {
    v <- x[g == l]
    base::sprintf(fmt, stats::median(v, na.rm = TRUE), stats::quantile(v, 0.25, na.rm = TRUE), stats::quantile(v, 0.75, na.rm = TRUE))
  })
  gf <- base::factor(g, levels = levs)
  p <- if(base::length(levs) == 2) stats::wilcox.test(x[g == levs[1]], x[g == levs[2]])$p.value else stats::kruskal.test(x ~ gf)$p.value
  smd <- base::sapply(levs[-1], function(l) smd_cont(x[g == l], x[g == levs[1]]))
  lvl <- if(show_n) base::paste0("Median [IQR]; n = ", base::paste(base::sapply(levs, function(l) fmt_n(base::sum(!base::is.na(x[g == l])))), collapse = "/")) else "Median [IQR]"
  out <- base::data.frame(Characteristic = label, Level = lvl, base::t(vals), P = fmt_p(p), base::t(base::sprintf("%.3f", smd)), check.names = FALSE)
  base::names(out) <- c("Characteristic", "Level", levs, "P", base::paste0("SMD_", levs[-1]))
  out
}
# Categorical variable rows (n (%); chi-square test; SMD of each group versus the reference group)
desc_cat <- function(x, g, levs, label, x_levels, x_labels) {
  ok <- !base::is.na(x) & !base::is.na(g)
  xf <- base::droplevels(base::factor(x[ok], levels = x_levels, labels = x_labels))
  gf <- base::factor(g[ok], levels = levs)
  tab <- base::table(xf, gf)
  pr <- base::sweep(tab, 2, base::colSums(tab), "/")
  vals <- base::matrix(base::sprintf("%d (%.1f)", base::as.integer(tab), base::as.numeric(pr) * 100), nrow = base::nrow(tab))
  p <- base::suppressWarnings(stats::chisq.test(tab)$p.value)
  smd <- base::sapply(levs[-1], function(l) smd_cat(base::as.numeric(pr[, l]), base::as.numeric(pr[, levs[1]])))
  k <- base::nrow(tab)
  out <- base::data.frame(Characteristic = c(label, base::rep("", k - 1)), Level = base::rownames(tab), vals, P = c(fmt_p(p), base::rep("", k - 1)), base::matrix(c(base::sprintf("%.3f", smd), base::rep("", (k - 1) * base::length(smd))), nrow = k, byrow = TRUE), check.names = FALSE)
  base::names(out) <- c("Characteristic", "Level", levs, "P", base::paste0("SMD_", levs[-1]))
  out
}
# Variable specification helpers (sc continuous, sk categorical)
sc <- function(var, label, digits = 1, show_n = FALSE) base::list(var = var, label = label, type = "cont", digits = digits, show_n = show_n)
sk <- function(var, label, levels = c(0, 1), labels = c("No", "Yes")) base::list(var = var, label = label, type = "cat", levels = levels, labels = labels)
# Build a characteristics table from a variable specification
build_table <- function(dat, gvar, levs, spec) dplyr::bind_rows(base::lapply(spec, function(s) if(s$type == "cont") desc_cont(dat[[s$var]], dat[[gvar]], levs, s$label, s$digits, s$show_n) else desc_cat(dat[[s$var]], dat[[gvar]], levs, s$label, s$levels, s$labels)))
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
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1:2, align = "left", part = "all")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}
# Save tables to docx (tabs is a list; non-empty names are printed as subheadings)
save_docx <- function(tabs, title, path) {
  doc <- officer::read_docx()
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(title, officer::fp_text(font.family = "Times New Roman", font.size = 10, bold = TRUE))))
  for(i in base::seq_along(tabs)) {
    nm <- if(base::is.null(base::names(tabs))) "" else base::names(tabs)[i]
    if(nm != "") doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(nm, officer::fp_text(font.family = "Times New Roman", font.size = 9, italic = TRUE))))
    doc <- flextable::body_add_flextable(doc, three_line(tabs[[i]]))
  }
  base::print(doc, target = path)
  base::cat("Saved:", path, "\n")
}
## Figure 1: data for the flow diagram (Figure 1.xlsx) ----
# Sequential exclusions for the analytic cohort and groups by baseline herpes zoster history
fig_cohort <- flow_all %>% dplyr::filter(Branch == "Analytic cohort") %>% dplyr::select(Step, Criterion, Excluded, Remaining)
fig_cohort <- dplyr::bind_rows(fig_cohort, base::data.frame(Step = c(98L, 99L), Criterion = c("Herpes zoster history", "No herpes zoster history"), Excluded = NA_integer_, Remaining = c(base::sum(HRS_Analysis$Shingles_9 == 1), base::sum(HRS_Analysis$Shingles_9 == 0))))
# Follow-up status at Waves 10-13 (overall and by baseline herpes zoster history; deaths are cumulative)
hz_grp <- base::ifelse(HRS_Analysis$Shingles_9 == 1, "Herpes zoster history", "No herpes zoster history")
fig_fu <- dplyr::bind_rows(base::lapply(10:13, function(w) {
  s <- HRS_Analysis[[base::paste0("Status_", w)]]
  ha <- if(w %in% c(11, 13)) HRS_Analysis[[base::paste0("Headache_", w)]] else base::rep(NA_real_, base::nrow(HRS_Analysis))
  dplyr::bind_rows(base::lapply(c("All", "Herpes zoster history", "No herpes zoster history"), function(k) {
    idx <- if(k == "All") base::rep(TRUE, base::length(s)) else hz_grp == k
    base::data.frame(Wave = w, Year = 2008 + (w - 9) * 2, Group = k, N = base::sum(idx), Interviewed = base::sum(s[idx] == "Interviewed"), Died_Cumulative = base::sum(s[idx] == "Dead"), Alive_Not_Interviewed = base::sum(s[idx] == "Alive_NR"), Headache_Observed = if(w %in% c(11, 13)) base::sum(!base::is.na(ha[idx])) else NA_integer_)
  }))
}))
# Target trial flow (vaccination was not recorded at Wave 12, so only the trials with time zero at Waves 10 and 11 are kept)
fig_tte <- TTE_Flow %>% dplyr::mutate(Trial = base::as.integer(base::gsub("\\D", "", Branch))) %>% dplyr::filter(Trial %in% c(10, 11)) %>% dplyr::select(Trial, Step, Criterion, Excluded, Remaining)
tte_grp <- TTE_Nested %>% dplyr::filter(Trial %in% c(10, 11)) %>% dplyr::count(Trial, Vaccinated, name = "Remaining") %>% dplyr::mutate(Step = base::ifelse(Vaccinated == 1, 98L, 99L), Criterion = base::ifelse(Vaccinated == 1, "Newly vaccinated", "Unvaccinated"), Excluded = NA_integer_) %>% dplyr::select(Trial, Step, Criterion, Excluded, Remaining)
fig_tte <- dplyr::bind_rows(fig_tte, tte_grp) %>% dplyr::arrange(Trial, Step)
openxlsx::write.xlsx(base::list("Analytic cohort flow" = fig_cohort, "Follow-up status" = fig_fu, "Target trial flow" = fig_tte), base::file.path(output_dir, "Figure 1.xlsx"), rowNames = FALSE)
base::cat("Saved: Figure 1.xlsx\n")
base::print(fig_cohort, row.names = FALSE)
base::print(fig_tte, row.names = FALSE)
## Table 1: baseline characteristics by herpes zoster history ----
t1_dat <- HRS_Analysis %>% dplyr::mutate(HZ_Group = base::ifelse(Shingles_9 == 1, "HZ", "NoHZ"))
spec_t1 <- base::list(sc("Age", "Age, years", 0), sk("Age_Group3", "Age group, years", c("<65", "65-74", ">=75"), c("<65", "65–74", "≥75")), sk("Female", "Sex", c(1, 0), c("Female", "Male")), sk("Race4", "Race/ethnicity", c("White", "Black", "Hispanic", "Other"), c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Other")), sk("Education", "Education", c("Low", "Medium", "High"), c("Less than upper secondary", "Upper secondary or vocational", "Tertiary")), sk("Marital", "Marital status", c("Married", "Divorced", "Widowed", "Single"), c("Married or partnered", "Separated or divorced", "Widowed", "Never married")), sk("Residence", "Residence", c("Urban", "Rural"), c("Urban", "Rural")), sc("BMI", "Body mass index, kg/m²", 1), sk("BMI_Cat", "Body mass index category, kg/m²", c("<25.0", "25.0-29.9", ">=30.0"), c("<25.0", "25.0–29.9", "≥30.0")), sk("Smoking_Current", "Current smoking"), sk("Drinking", "Current drinking"), sk("Headache_9", "Headache"), sk("Pain_Severity", "General pain severity", 0:3, c("None", "Mild", "Moderate", "Severe")), sk("Pain_Interference", "Pain limits usual activities"), sk("Back_Pain", "Back pain"), sk("Dizziness", "Dizziness"), sk("Fatigue", "Fatigue"), sc("CRP_Base", "C-reactive protein, mg/L", 2, TRUE), sc("Cystatin_Base", "Cystatin C, mg/L", 2, TRUE), sk("Sleep_Rested", "Feeling rested on waking", 1:3, c("Most of the time", "Sometimes", "Rarely or never")), sk("Sleep_Medication", "Sleep medication use"), sc("CESD_8", "Depressive symptoms (CESD-8)", 0), sc("Cognition_27", "Cognition score (0–27)", 0), sk("ADL_Score", "ADL difficulties", 0:3, c("0", "1", "2", "3")), sk("Diabetes_Mellitus", "Diabetes"), sk("Cancer", "Cancer"), sk("Hypertension", "Hypertension"), sk("Heart_Disease", "Heart disease"), sk("Chronic_Lung_Disease", "Chronic lung disease"), sk("Vaccine_9", "Shingles vaccination (ever)"))
table1 <- build_table(t1_dat, "HZ_Group", c("NoHZ", "HZ"), spec_t1)
base::names(table1) <- c("Characteristic", "Level", base::paste0("No herpes zoster history (n = ", fmt_n(base::sum(t1_dat$HZ_Group == "NoHZ")), ")"), base::paste0("Herpes zoster history (n = ", fmt_n(base::sum(t1_dat$HZ_Group == "HZ")), ")"), "P value", "SMD")
save_docx(base::list(table1), "Table 1. Baseline characteristics of the analytic cohort by herpes zoster history at Wave 9 (2008), Health and Retirement Study", base::file.path(output_dir, "Table 1.docx"))
## Supplementary Table S1: variable definitions, source variables, measurement waves, and coding ----
tableS1 <- base::data.frame(Variable = c("Herpes zoster history", "New-onset herpes zoster", "Headache", "Age", "Sex", "Race/ethnicity", "Education", "Marital status", "Residence", "Body mass index", "Current smoking", "Current drinking", "Chronic conditions", "General pain severity", "Pain limits usual activities", "Back pain", "Dizziness", "Fatigue", "Feeling rested on waking", "Sleep medication use", "Depressive symptoms", "Cognition score", "ADL difficulties", "C-reactive protein", "Cystatin C", "Shingles vaccination", "Influenza vaccination", "Cholesterol test", "Falls", "Interview status, proxy interview, nursing-home residence", "Survey weight"),
                            Role = c("Exposure", "Exposure and outcome (at-risk cross-lagged regressions)", "Outcome", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Covariate; mediator", "Exposure (target trial)", "Covariate; negative-control exposure", "Covariate", "Negative-control outcome", "Eligibility; follow-up status", "Sensitivity analysis"),
                            Source = c("Harmonized HRS r[w]shingle (core item C240)", "Derived from r[w]shingle", "Harmonized HRS r[w]headache (core item C147: LC147 in 2008, NC147 in 2012, PC147 in 2016); not administered to returning respondents in 2010 (MC147) or 2014 (OC147) per the skip instruction in Section C (Physical Health) of the HRS 2010 and 2014 Core questionnaires", "RAND HRS r9agey_b", "RAND HRS rasex", "RAND HRS raracem, rahispan", "Harmonized HRS raeducl", "RAND HRS r9mstat", "Harmonized HRS h9rural", "Measured (Harmonized HRS r9mbmi or RAND r9pmbmi), otherwise self-reported (RAND r9bmi)", "RAND HRS r9smoken", "RAND HRS r9drink", "RAND HRS r9diabe, r9cancre, r9hibpe, r9hearte, r9lunge", "Harmonized HRS r[w]painfr, r[w]painlv", "Harmonized HRS r[w]paina", "Harmonized HRS r[w]backp (core item C146)", "Harmonized HRS r[w]dizzy (core item C145)", "Harmonized HRS r[w]fatigue (core item C148)", "Harmonized HRS r[w]rested", "Harmonized HRS r[w]rxslp", "RAND HRS r[w]depres, effort, sleepr, whappy, flone, enlife, fsad, going", "RAND HRS r[w]imrc, dlrc, ser7, bwc20", "RAND HRS r[w]batha, eata, dressa", "HRS Biomarker Data (dried blood spots, NHANES-equivalent values)", "HRS Biomarker Data (dried blood spots, NHANES-equivalent values)", "Harmonized HRS r[w]shnglshte (core item C246)", "RAND HRS r[w]flusht", "RAND HRS r9cholst", "Harmonized HRS r[w]fall; RAND HRS r[w]fallen", "RAND HRS r[w]iwstat, r9proxy, r9nhmliv", "RAND HRS r9wtresp"),
                            Waves = c("2008 (baseline); 2010–2016", "2008–2012 and 2012–2016; each 2-year interval", "2008, 2012, 2016", "2008", "Time-invariant", "Time-invariant", "Time-invariant", "2008", "2008", "2008", "2008", "2008", "2008", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "2008; 2012", "Baseline 2008 (half-sample B) or 2006 (half-sample A); mediator 2010 (A) or 2012 (B)", "Baseline 2008 (half-sample B) or 2006 (half-sample A); mediator 2010 (A) or 2012 (B)", "2008–2012", "2008–2012", "2008", "2012–2016", "2008–2016", "2008"),
                            Coding = c("Cumulative indicator of ever-reported shingles (0/1)", "1 = first report during the interval, 0 = no report; defined only for participants at risk (no history at the start of the interval); participants with prior history are not at risk and are excluded from the corresponding equations", "Yes/No; asked in 2008, 2012 and 2016; returning respondents skipped in 2010 and 2014 (Supplementary Table S5)", "Years at interview", "Female/Male", "Non-Hispanic White, non-Hispanic Black, Hispanic, other", "Less than upper secondary; upper secondary or vocational; tertiary", "Married or partnered; separated or divorced; widowed; never married", "Urban/rural", "kg/m²", "Yes/No", "Yes/No", "Ever doctor-diagnosed (Yes/No)", "None (not often troubled with pain), mild, moderate, severe", "Yes/No; No if not often troubled with pain", "Yes/No", "Yes/No", "Yes/No", "Most of the time; sometimes; rarely or never", "Yes/No", "CESD-8 count, 0–8 (positive items reversed)", "Sum score, 0–27", "Count, 0–3", "mg/L; observed values only", "mg/L; observed values only", "Ever vaccinated (Yes/No)", "Flu shot in previous 2 years (Yes/No)", "Cholesterol test in previous 2 years (Yes/No)", "Fallen since previous interview (Yes/No)", "—", "Respondent-level analysis weight"), check.names = FALSE)
save_docx(base::list(tableS1), "Supplementary Table S1. Variable definitions, Health and Retirement Study source variables, measurement waves, and coding for the analytic cohort", base::file.path(output_dir, "Table S1.docx"))
## Supplementary Tables S2 and S3: age distribution of Wave 9 respondents and sequential exclusions ----
w9_all <- HRS_Ext %>% dplyr::filter(Wave == 9, In_Wave == 1)
age_cut <- base::cut(w9_all$Age, breaks = c(-Inf, 50, 55, 60, 65, 70, 75, 80, 85, 90, Inf), right = FALSE, labels = c("<50", "50–54", "55–59", "60–64", "65–69", "70–74", "75–79", "80–84", "85–89", "≥90"))
tab_s2 <- base::as.data.frame(base::table(age_cut), stringsAsFactors = FALSE)
tab_s2 <- base::data.frame(`Age group, years` = c(tab_s2$age_cut, "Total"), n = fmt_n(c(tab_s2$Freq, base::sum(tab_s2$Freq))), `%` = base::sprintf("%.1f", c(tab_s2$Freq / base::sum(tab_s2$Freq) * 100, 100)), check.names = FALSE)
tab_s3 <- fig_cohort %>% dplyr::filter(Step < 98) %>% dplyr::transmute(Step = base::ifelse(Step == 0, "—", base::as.character(Step)), Criterion, `Excluded, n` = base::ifelse(base::is.na(Excluded), "—", fmt_n(Excluded)), `Remaining, n` = fmt_n(Remaining))
save_docx(base::list(tab_s2), "Supplementary Table S2. Age distribution of Wave 9 (2008) respondents", base::file.path(output_dir, "Table S2.docx"))
save_docx(base::list(tab_s3), "Supplementary Table S3. Sequential exclusions leading to the analytic cohort from Wave 9 (2008) respondents", base::file.path(output_dir, "Table S3.docx"))
## Supplementary Table S4: included versus excluded Wave 9 respondents ----
s4_dat <- w9_all %>% dplyr::mutate(Group = base::ifelse(ID %in% HRS_Analysis$ID, "Included", "Excluded"), Age_Group5 = base::cut(Age, breaks = c(-Inf, 60, 65, 75, 86, Inf), right = FALSE, labels = c("<60", "60-64", "65-74", "75-85", ">85")), Female = base::as.integer(Gender == "Female"), Race4 = dplyr::case_when(Hispanic == 1 ~ "Hispanic", Hispanic == 0 & Race_Ethnicity == 1 ~ "White", Hispanic == 0 & Race_Ethnicity == 2 ~ "Black", Hispanic == 0 & Race_Ethnicity == 3 ~ "Other", TRUE ~ NA_character_))
spec_s3 <- base::list(sc("Age", "Age, years", 0), sk("Age_Group5", "Age group, years", c("<60", "60-64", "65-74", "75-85", ">85"), c("<60", "60–64", "65–74", "75–85", ">85")), sk("Female", "Sex", c(1, 0), c("Female", "Male")), sk("Race4", "Race/ethnicity", c("White", "Black", "Hispanic", "Other"), c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Other")), sk("Education", "Education", c(0, 1, 2), c("Less than upper secondary", "Upper secondary or vocational", "Tertiary")), sk("Marital_Status", "Marital status", c("Married", "Divorced", "Widowed", "Single"), c("Married or partnered", "Separated or divorced", "Widowed", "Never married")), sk("Diabetes_Mellitus", "Diabetes"), sk("Hypertension", "Hypertension"), sk("Shingles", "Herpes zoster history"), sk("Headache", "Headache"), sc("CESD_8", "Depressive symptoms (CESD-8)", 0))
tab_s4 <- build_table(s4_dat, "Group", c("Included", "Excluded"), spec_s3)
base::names(tab_s4) <- c("Characteristic", "Level", base::paste0("Included (n = ", fmt_n(base::sum(s4_dat$Group == "Included")), ")"), base::paste0("Excluded (n = ", fmt_n(base::sum(s4_dat$Group == "Excluded")), ")"), "P value", "SMD")
save_docx(base::list(tab_s4), "Supplementary Table S4. Comparison of included and excluded Wave 9 (2008) respondents", base::file.path(output_dir, "Table S4.docx"))
## Supplementary Tables S5 and S6: follow-up status, administration of item C147, and new-onset herpes zoster by interval ----
n_all <- base::nrow(HRS_Analysis)
tab_s5_fu <- dplyr::bind_rows(base::lapply(10:13, function(w) {
  s <- HRS_Analysis[[base::paste0("Status_", w)]]
  iv <- s == "Interviewed"
  px <- HRS_Analysis[[base::paste0("Proxy_", w)]] %in% c(1, 2)
  hz <- !base::is.na(HRS_Analysis[[base::paste0("Shingles_", w)]])
  ha <- if(w %in% c(11, 13)) fmt_n(base::sum(iv & !base::is.na(HRS_Analysis[[base::paste0("Headache_", w)]]))) else "Not asked"
  base::data.frame(`Wave (year)` = base::paste0(w, " (", 2008 + (w - 9) * 2, ")"), `Interviewed, n (%)` = base::sprintf("%s (%.1f)", fmt_n(base::sum(iv)), base::sum(iv) / n_all * 100), `Proxy interviews, n` = fmt_n(base::sum(iv & px)), `Headache assessed, n` = ha, `Herpes zoster status available, n` = fmt_n(base::sum(iv & hz)), `Cumulative deaths, n (%)` = base::sprintf("%s (%.1f)", fmt_n(base::sum(s == "Dead")), base::sum(s == "Dead") / n_all * 100), `Alive, not interviewed, n (%)` = base::sprintf("%s (%.1f)", fmt_n(base::sum(s == "Alive_NR")), base::sum(s == "Alive_NR") / n_all * 100), check.names = FALSE)
}))
# New-onset herpes zoster rows (events, participants at risk, cumulative incidence, and incidence per 1,000 person-years using the nominal interval length)
inc_row <- function(lab, ev, risk_idx, years) {
  n <- base::sum(risk_idx)
  e <- base::sum(ev[risk_idx] == 1)
  base::data.frame(Interval = lab, `At risk, n` = fmt_n(n), `New-onset herpes zoster, n` = fmt_n(e), `Cumulative incidence, %` = base::sprintf("%.1f", e / n * 100), `Incidence per 1,000 person-years` = base::sprintf("%.1f", e / (n * years) * 1000), check.names = FALSE)
}
a <- HRS_Analysis
tab_s6 <- dplyr::bind_rows(inc_row("2008–2010 (Wave 9 to 10)", a$HZ_Inc_10, !base::is.na(a$HZ_Inc_10), 2), inc_row("2010–2012 (Wave 10 to 11)", a$HZ_Inc_11, !base::is.na(a$HZ_Inc_11), 2), inc_row("2012–2014 (Wave 11 to 12)", a$HZ_Inc_12, !base::is.na(a$HZ_Inc_12), 2), inc_row("2014–2016 (Wave 12 to 13)", a$HZ_Inc_13, !base::is.na(a$HZ_Inc_13), 2), inc_row("2008–2012 (panel interval 1)", a$HZ_New_9_11, a$Shingles_9 == 0 & !base::is.na(a$HZ_New_9_11), 4), inc_row("2012–2016 (panel interval 2)", a$HZ_New_11_13, a$HZ_Cum_11 %in% 0 & !base::is.na(a$HZ_New_11_13), 4))
# Administration of headache item C147 by wave (responses among interviewed cohort members; raw codes 1 = yes, 5 = no, 8/9 = don't know/refused; missing = not asked under the questionnaire skip pattern)
c147_lab <- function(x) dplyr::case_when(x == 1 ~ "Yes", x == 5 ~ "No", x %in% c(8, 9) ~ "DKRF", TRUE ~ "Skip")
c147_dat <- HRS_Ext %>% dplyr::filter(Wave %in% 9:13, In_Wave == 1, ID %in% HRS_Analysis$ID) %>% dplyr::mutate(C147 = c147_lab(Headache_Raw))
tab_s5_c147 <- c147_dat %>% dplyr::group_by(Wave) %>% dplyr::summarise(`Interviewed, n` = fmt_n(dplyr::n()), `Yes, n` = fmt_n(base::sum(C147 == "Yes")), `No, n` = fmt_n(base::sum(C147 == "No")), `Don't know or refused, n` = fmt_n(base::sum(C147 == "DKRF")), `Not asked (skip pattern), n (%)` = base::sprintf("%s (%.1f)", fmt_n(base::sum(C147 == "Skip")), base::mean(C147 == "Skip") * 100), .groups = "drop") %>% dplyr::mutate(`Wave (year)` = base::paste0(Wave, " (", 2008 + (Wave - 9) * 2, ")"), `Core questionnaire item` = base::paste0(c("L", "M", "N", "O", "P")[Wave - 8], "C147")) %>% dplyr::select(`Wave (year)`, `Core questionnaire item`, dplyr::everything(), -Wave)
base::print(tab_s5_c147, row.names = FALSE)
# Save the C147 administration table as a check file
openxlsx::write.xlsx(base::list("C147 administration" = tab_s5_c147), base::file.path(output_dir, "Check_C147_item_administration.xlsx"), rowNames = FALSE)
save_docx(base::list("Follow-up status" = tab_s5_fu, "Administration of item C147 among interviewed cohort members" = tab_s5_c147), "Supplementary Table S5. Follow-up status and administration of the persistent headache item (C147) by wave in the analytic cohort", base::file.path(output_dir, "Table S5.docx"))
save_docx(base::list(tab_s6), "Supplementary Table S6. New-onset herpes zoster by interval in the analytic cohort", base::file.path(output_dir, "Table S6.docx"))
base::print(tab_s6, row.names = FALSE)
## Supplementary Table S7: baseline characteristics by follow-up status ----
s7_dat <- HRS_Analysis %>% dplyr::mutate(Married = base::as.integer(Marital == "Married"), ADL_Any = base::as.integer(ADL_Score >= 1))
spec_s5 <- base::list(sc("Age", "Age, years", 0), sk("Female", "Female"), sk("Shingles_9", "Herpes zoster history"), sk("Headache_9", "Headache"), sk("Married", "Married or partnered"), sk("Diabetes_Mellitus", "Diabetes"), sk("Hypertension", "Hypertension"), sk("Heart_Disease", "Heart disease"), sc("CESD_8", "Depressive symptoms (CESD-8)", 0), sk("ADL_Any", "Any ADL difficulty"))
s7_levs <- c("Interviewed", "Dead", "Alive_NR")
make_s7 <- function(w) {
  tab <- build_table(s7_dat, base::paste0("Status_", w), s7_levs, spec_s5)
  cnt <- base::sapply(s7_levs, function(l) fmt_n(base::sum(s7_dat[[base::paste0("Status_", w)]] == l)))
  base::names(tab) <- c("Characteristic", "Level", base::paste0("Interviewed (n = ", cnt[1], ")"), base::paste0("Died (n = ", cnt[2], ")"), base::paste0("Alive, not interviewed (n = ", cnt[3], ")"), "P value", "SMD, died vs interviewed", "SMD, not interviewed vs interviewed")
  tab
}
save_docx(base::list("Follow-up status at Wave 11 (2012)" = make_s7(11), "Follow-up status at Wave 13 (2016)" = make_s7(13)), "Supplementary Table S7. Baseline characteristics by follow-up status at Waves 11 and 13 in the analytic cohort", base::file.path(output_dir, "Table S7.docx"))
base::cat("\nDone: Figure 1.xlsx, Table 1.docx, Table S1-S7.docx, Check_C147_item_administration.xlsx\n")
