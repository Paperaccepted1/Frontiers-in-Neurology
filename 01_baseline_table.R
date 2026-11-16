# =============================================================================
# 01  Baseline characteristics by shingles status (Table 1)
#
# * Distribution-based summary choice: continuous variables with |skewness| > 1
#   are summarised as median [IQR] and compared with the Kruskal-Wallis test;
#   zero-inflated scores (> 70% zeros) are summarised as mean (SD) because the
#   IQR is degenerate; other continuous variables use mean (SD) and t-tests.
#   (Shapiro-Wilk is not used: in large samples it rejects normality for any
#   trivial deviation and its result depends on random subsampling.)
# * Categorical variables: chi-square test, or Fisher's exact test when any
#   expected cell count is < 5.
# * Standardized mean differences and the proportion of missing values are
#   reported for every variable.
# =============================================================================

source("config.R")
source(file.path("R", "utils.R"))
suppressPackageStartupMessages(library(tableone))

log_header("01  Baseline characteristics by shingles status")

dat <- load_analysis_data()
bl  <- dat[dat$Wave == CONFIG$waves[["t1"]], ]
bl  <- bl[!is.na(bl$Shingles), ]
log_msg("Baseline wave: %s | participants: %d", CONFIG$waves[["t1"]], nrow(bl))

bl$Group <- factor(bl$Shingles, levels = c(0, 1), labels = c("No shingles", "Shingles"))

table_vars <- c(
  "Age", "Gender", "Race", "Education", "Marital_Status", "Residence",
  "BMI", "Smoking", "Drinking",
  "Headache",
  "Pain_Level", "Pain_Frequency", "Pain_Interference", "Back_Pain",
  "Dizziness", "Fatigue",
  "CRP", "Cystatin",
  "Rested_Feeling", "Sleep_Medication",
  "CESD_8", "Total_Cognition", "ADL_Total_Score",
  "Diabetes_Mellitus", "Cancer", "Hypertension", "Heart_Disease", "Chronic_Lung_Disease",
  "Shingles_Vaccine"
)
table_vars <- intersect(table_vars, names(bl))

# Ordinal items reported as categories
ordinal_as_categorical <- intersect(c("Pain_Frequency", "Rested_Feeling"), table_vars)

for (v in intersect(BINARY_VARS, table_vars)) {
  bl[[v]] <- factor(bl[[v]], levels = c(0, 1), labels = c("No", "Yes"))
}
for (v in ordinal_as_categorical) bl[[v]] <- factor(bl[[v]])

cat_vars <- table_vars[vapply(table_vars, function(v) {
  x <- bl[[v]]
  is.factor(x) || is.character(x) || length(unique(stats::na.omit(x))) <= 5
}, logical(1))]
cont_vars <- setdiff(table_vars, cat_vars)

dist_info <- data.frame(
  Variable  = cont_vars,
  Skewness  = vapply(cont_vars, function(v) skewness(bl[[v]]), numeric(1)),
  Zero_Prop = vapply(cont_vars, function(v) mean(bl[[v]] == 0, na.rm = TRUE), numeric(1))
)
dist_info$Summary <- with(dist_info, ifelse(Zero_Prop > 0.7, "mean (SD), zero-inflated",
                                            ifelse(abs(Skewness) > 1, "median [IQR]", "mean (SD)")))
nonnormal_vars <- dist_info$Variable[dist_info$Summary == "median [IQR]"]

exact_vars <- cat_vars[vapply(cat_vars, function(v) {
  tb <- table(bl[[v]], bl$Group)
  if (any(dim(tb) < 2)) return(FALSE)
  exp_counts <- suppressWarnings(stats::chisq.test(tb)$expected)
  any(exp_counts < 5)
}, logical(1))]

log_msg("Categorical: %d | continuous: %d (median [IQR]: %d) | Fisher exact: %d",
        length(cat_vars), length(cont_vars), length(nonnormal_vars), length(exact_vars))

for (v in table_vars) attr(bl[[v]], "label") <- label_of(v)

tab <- CreateTableOne(vars = table_vars, strata = "Group", data = bl,
                      factorVars = cat_vars, addOverall = TRUE, test = TRUE)

tab_mat <- print(tab, nonnormal = nonnormal_vars, exact = exact_vars,
                 showAllLevels = FALSE, varLabels = TRUE, smd = TRUE, missing = TRUE,
                 printToggle = FALSE, noSpaces = TRUE, quote = FALSE,
                 contDigits = 1, catDigits = 1, pDigits = 3)

table_df <- data.frame(Characteristic = rownames(tab_mat), tab_mat,
                       check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE)

n_row <- table_df[1, ]
table_df <- table_df[-1, ]
grp_cols <- c("Overall", levels(bl$Group))
for (g in grp_cols) {
  names(table_df)[names(table_df) == g] <- sprintf("%s (n = %s)", g, n_row[[g]])
}
table_df$test <- NULL
names(table_df)[names(table_df) == "p"]       <- "P value"
names(table_df)[names(table_df) == "Missing"] <- "Missing, %"

table_df$Characteristic <- trimws(gsub(" = Yes", "", table_df$Characteristic, fixed = TRUE))
table_df$Characteristic <- gsub("^X\\d*$", "", table_df$Characteristic)
level_rows <- !grepl("\\(", table_df$Characteristic) & table_df$Characteristic != ""
table_df$Characteristic[level_rows] <- paste0("    ", table_df$Characteristic[level_rows])

note <- paste(
  "Values are n (%), mean (SD) or median [IQR].",
  "P values from t-tests (mean (SD)), Kruskal-Wallis tests (median [IQR]),",
  "chi-square tests or Fisher's exact tests (expected cell count < 5).",
  "SMD, standardized mean difference; ADL, activities of daily living;",
  "CES-D, Center for Epidemiologic Studies Depression scale."
)

title <- sprintf("Table 1. Baseline characteristics of participants by shingles status (wave %s)",
                 CONFIG$waves[["t1"]])

save_docx_tables(list(list(title = title, data = table_df, note = note)),
                 out_path("tables", "Table1_baseline_characteristics.docx"))
save_workbook(list(Table1 = table_df, Distribution_Rules = dist_info),
              out_path("tables", "Table1_baseline_characteristics.xlsx"))

log_msg("Shingles prevalence: %.1f%%", 100 * mean(bl$Group == "Shingles"))
log_msg("Headache prevalence: %.1f%%", 100 * mean(bl$Headache == "Yes", na.rm = TRUE))
save_session_info("01_baseline_table")
