# ============================================================
# 06_statistical_analysis.R
# FinScope Zambia 2020
# Survey-adjusted statistical analysis
# ============================================================

# Loading required packages
library(dplyr)
library(survey)
library(haven)


# Loading Fincope_EDA Dataset 
Finscope_EDA <- readRDS("C:/Users/user/Documents/DATA ANALYTICS/Zambia_Financial_Inclusion_Analysis/Data/Finscope_EDA.rds")

# Recreating survey design
Finscope_design <- svydesign(
  ids = ~Cluster,
  weights = ~Final_Indivi_weight,
  data = Finscope_EDA,
  nest = TRUE
)


# ------------------------------------------------------------
# 1. Residence and financial inclusion category
# ------------------------------------------------------------

Residence_test <- svychisq(~ residence + inclusion_category, design = Finscope_design,
                            statistic = "F")
print(Residence_test)


# ------------------------------------------------------------
# 2. Sex and financial inclusion category
# ------------------------------------------------------------
Sex_test <- svychisq( ~ sex  + inclusion_category, design = Finscope_design,
                      statistic = "F")
print(Sex_test)

# ------------------------------------------------------------
# 3. Province and financial inclusion category
# ------------------------------------------------------------
Province_test <- svychisq(~ Province + inclusion_category, design = Finscope_design,
                          statistic = "F")
print(Province_test)

# ------------------------------------------------------------
# 4. Residence and formal financial inclusion
# ------------------------------------------------------------
Formal_Residence_test <- svychisq(~ residence + FORMAL_INCLUSION, design = Finscope_design,
                                  statistic = "F")
print(Formal_Residence_test)

# ------------------------------------------------------------
# 5. Residence and informal financial inclusion
# ------------------------------------------------------------

Informal_Residence_test <- svychisq(~ residence + INFORMAL_INCLUSION, design = Finscope_design,
                                  statistic = "F")
print(Informal_Residence_test)


# ------------------------------------------------------------
# 6. Consolidated statistical results
# ------------------------------------------------------------


Statistical_results <- data.frame( Test = c("Residence and inclusion category",
                                            "Sex and financial inclusion",
                                            "Province and financial inclusion",
                                            "Residence and formal financial inclusion",
                                            "Residence and informal financial inclusion"),
                                   F_Statistic = c(259.36, 22.3, 23.15, 618.68, 6.5381),
                                   Numerator_df = c(2.8078, 2.8748, 21.256, 1, 1),
                                   Denominator_df = c(2428.7329, 2486.7108, 18386.363, 865, 865),
                                   P_value = c(2.2e-16, 9.284e-14, 2.2e-16, 2.2e-16, 0.01073),
                                   Significance = rep("Significant at 5%", 5)
  
)

print(Statistical_results)

# Create a csv for Statistical_results
output_dir<- "C:/Users/user/Documents/DATA ANALYTICS/Zambia_Financial_Inclusion_Analysis/Outputs/Summary_tables"

write.csv(Statistical_results, file.path(output_dir,"Statistical_results.csv"), row.names = FALSE)