# ============================================================
# PROJECT: Zambia Financial Inclusion Analysis
# SCRIPT: 07_dashboard_preparation.R
# PURPOSE: Prepare and validate Power BI dashboard datasets
# ============================================================

# 1. Load required packages

library(dplyr)
library(survey)
library(haven)


# 2. Define project directories

project_dir <- "C:/Users/user/Documents/DATA ANALYTICS/Zambia_Financial_Inclusion_Analysis"

data_dir <- file.path(project_dir, "Data")

output_dir <- file.path(
  project_dir,
  "Outputs",
  "Summary_tables"
)


# 3. Load the prepared analysis dataset

Finscope_EDA <- readRDS(
  file.path(data_dir, "Finscope_EDA.rds")
)


# 4. Reconstruct the survey design

Finscope_design <- svydesign(
  ids = ~Cluster,
  weights = ~Final_Indivi_weight,
  data = Finscope_EDA,
  nest = TRUE
)


# 5. Confirm successful setup

dim(Finscope_EDA)

summary(weights(Finscope_design))

# ------------------------------------------------------------
# 6. Provincial financial inclusion estimates
# ------------------------------------------------------------

# Calculate weighted population by province and category

Province_weighted <- svytable(
  ~ Province + inclusion_category,
  design = Finscope_design
)

# Convert the result into a data frame

Province_summary <- as.data.frame(Province_weighted)

# Rename columns

names(Province_summary) <- c(
  "province_code",
  "inclusion_category",
  "weighted_population"
)

# Calculate percentages within each province

Province_summary <- Province_summary %>%
  group_by(province_code) %>%
  mutate(
    percentage = weighted_population /
      sum(weighted_population) * 100
  ) %>%
  ungroup()

# Inspect the results

print(Province_summary)

# Add province names

Province_summary <- Province_summary %>%
  mutate(
    province = recode(
      as.character(province_code),
      "1" = "Central",
      "2" = "Copperbelt",
      "3" = "Eastern",
      "4" = "Luapula",
      "5" = "Lusaka",
      "6" = "Muchinga",
      "7" = "Northern",
      "8" = "North Western",
      "9" = "Southern",
      "10" = "Western"
    )
  )

# Check the results

print(Province_summary)

# Check the number of provinces and categories
n_distinct(Province_summary$province)
n_distinct(Province_summary$inclusion_category)

# Check that each province has four categories
Province_summary %>%
  count(province)

# Check that percentages add up to 100% per province
Province_summary %>%
  group_by(province) %>%
  summarise(
    total_percentage = sum(percentage)
  )

# Check weighted population totals
sum(Province_summary$weighted_population)

# Arrange columns for the Power BI dataset
Province_summary <- Province_summary %>%
  select(
    province,
    province_code,
    inclusion_category,
    weighted_population,
    percentage
  )

# Export the provincial dashboard dataset
write.csv(
  Province_summary,
  file.path(output_dir, "Dashboard_province.csv"),
  row.names = FALSE
)


project_dir <- "C:/Users/user/Documents/DATA ANALYTICS/Zambia_Financial_Inclusion_Analysis"
list.files(file.path(project_dir, "Outputs"), recursive = TRUE, full.names = TRUE) 

summary_dir <- file.path(project_dir, "Outputs", "Summary_tables")

Dashboard_overall <- read.csv(file.path(summary_dir,"Dashboard_overall.csv"))
Dashboard_residence <- read.csv(file.path(summary_dir,"Dashboard_residence.csv"))
Dashboard_sex <- read.csv(file.path(summary_dir,"Dashboard_sex.csv"))

# Inspect the structure of each table

str(Dashboard_overall)
str(Dashboard_residence)
str(Dashboard_sex)

# Inspect province codes
table(Finscope_EDA$Province, useNA = "ifany")

# Inspect province variable structure
str(Finscope_EDA$Province)

# Inspect inclusion categories
table(Finscope_EDA$inclusion_category, useNA = "ifany")

file.exists(file.path(output_dir, "Dashboard_province.csv"))


# ------------------------------------------------------------
# 7. Provincial financial inclusion by residence
# ------------------------------------------------------------

Province_residence_weighted <- svytable(
  ~Province + residence + inclusion_category,
  design = Finscope_design
)

# Convert to a data frame
Province_residence_summary <- as.data.frame(
  Province_residence_weighted
)

# Rename columns
names(Province_residence_summary) <- c(
  "province_code",
  "residence",
  "inclusion_category",
  "weighted_population"
)

# Calculate percentages within each province and residence
Province_residence_summary <- Province_residence_summary %>%
  group_by(province_code, residence) %>%
  mutate(
    percentage = weighted_population /
      sum(weighted_population) * 100
  ) %>%
  ungroup()

# Add province names
Province_residence_summary <- Province_residence_summary %>%
  mutate(
    province = recode(
      as.character(province_code),
      "1" = "Central",
      "2" = "Copperbelt",
      "3" = "Eastern",
      "4" = "Luapula",
      "5" = "Lusaka",
      "6" = "Muchinga",
      "7" = "Northern",
      "8" = "North Western",
      "9" = "Southern",
      "10" = "Western"
    )
  )

# Arrange columns for Power BI
Province_residence_summary <- Province_residence_summary %>%
  select(
    province,
    province_code,
    residence,
    inclusion_category,
    weighted_population,
    percentage
  )

# Export
write.csv(
  Province_residence_summary,
  file.path(output_dir, "Dashboard_province_residence.csv"),
  row.names = FALSE
)

dim(Province_residence_summary)

Province_residence_summary %>%
  count(province, residence)

Province_residence_summary %>%
  group_by(province, residence) %>%
  summarise(
    total_percentage = sum(percentage),
    .groups = "drop"
  )

sum(Province_residence_summary$weighted_population)

