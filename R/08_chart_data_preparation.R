# ============================================================
# PROJECT: Zambia Financial Inclusion Analysis
# SCRIPT: 08_chart_data_preparation.R
# PURPOSE:
# Prepare aggregated, survey-weighted datasets for selected
# Power BI / Deneb visuals.
# ============================================================


# Libraries 
library(dplyr)
library(survey)

# Defining project directories

project_dir <- "C:/Users/user/Documents/DATA ANALYTICS/Zambia_Financial_Inclusion_Analysis"

data_dir <- file.path(project_dir,"Data")
output_dir <- file.path(project_dir, "Outputs", "Summary_tables")

if (!dir.exists(output_dir)) { dir.create(output_dir, recursive = TRUE)}


# Loading Finscope_EDA.rds

 Finscope_EDA <- readRDS( file.path(data_dir, "Finscope_EDA.rds"))
 
# Checking if required variables are available
 
 required_vars <- c("B1_5", "Cluster", "Final_Indivi_weight", "Province", "residence",
                    "sex", "inclusion_category")
 
 missing_vars <- setdiff(required_vars, names(Finscope_EDA))
 
 if (length(missing_vars) > 0) {stop( "The following required variables are missing: ",
     paste(missing_vars, collapse = ", ")}
 
 
 if (!is.numeric(Finscope_EDA$B1_5)) {stop("B1_5 is present but is not numeric. Inspect its coding before continuing.")}
 
 
 if (anyNA(Finscope_EDA$Cluster) || anyNA(Finscope_EDA$Final_Indivi_weight)){
    stop("Cluster or Final_Indivi_weight contains missing values. Inspect before continuing")
 }
 
 
# Creating the variables 
 
 expected_categories <- c("Formal and Informal", "Formal only", "Informal only", "Neither")
 
 observed_categories <- unique( as.character(Finscope_EDA$inclusion_category))
 
 unexpected_categories <- setdiff(observed_categories, expected_categories)
 
  
 if (length(unexpected_categories) > 0) {stop("Unexpected inclusion_category value(s): ",
                                              paste(unexpected_categories, collapse = ", "))}
 
 Finscope_EDA <- Finscope_EDA %>% 
   mutate(inclusion_category = factor(as.character(inclusion_category),
                                          Levels = expected_categories),
                                         
                                          Overall_inclusion = as.numeric(inclusion_category != "Neither"),
                                         
                                          Formal_inclusion = as.numeric(inclusion_category %in% c("Formal and Informal", "Formal only")),
                                          
                                          Informal_inclusion = as.numeric(inclusion_category %in% c("Formal and Informal", "Informal only")),
                                                                          
                                          Financial_exclusion = as.numeric(inclusion_category == "Neither"),
          
                                          Age_group = cut(B1_5, breaks = c(15, 25, 35, 45, 55, 65, 75, 85, 95, 100),
                                                          right = FALSE, include.lowest = TRUE,
                                                          labels = c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74",
                                                                     "75-84", "85-94", "95-99")),
          
                                          Province = recode(as.character(Province), "1" = "Central", "2" = "Copperbelt","3" = "Eastern", 
                                                            "4" = "Luapula", "5" = "Lusaka", "6" = "Muchinga",
                                                            "7" = "Northern", "8" = "North Western", "9" = "Southern","10" = "Western",
                                                            .default = NA_character))
# Recreate the survey design
 
 Finscope_design <- svydesign( ids = ~Cluster, weights = ~Final_Indivi_weight, data = Finscope_EDA, nest = TRUE)
 
# Checking weighted population
 
 National_weighted_total <- sum( weights(Finscope_design), na.rm = TRUE)
 
 print(National_weighted_total)
 
# Estimates, standard errors and confidence intervals for formal, informal, overall_inclusion and financial exclusion
 
 Indicator_CI <- function(design_object, group_name, group_value) {
   
   Estimates <- svymean( ~Overall_inclusion + Formal_inclusion + Informal_inclusion + Financial_exclusion,
                         design = design_object, na.rm = TRUE)
   
   Intervals <- confint(Estimates)
   
   Result <- data.frame( Indicator = names(coef(Estimates)),
                         Estimate = as.numeric(coef(Estimates)),
                         Standard_error = as.numeric(SE(Estimates)),
                         Lower_95 = as.numeric(Intervals[, 1]),
                         Upper_95 = as.numeric(Intervals[, 2]))
   
   Result$group_variable <- group_name
   Result$group_variable <- as.character(group_value)
   
   Result %>% mutate( across(c(Estimate, Standard_error, Lower_95, Upper_95),
                             ~ .x * 100)) %>% select(group_variable, group_value, Indicator, Estimate, Standard_error, Lower_95, Upper_95)}
 
 # National confidence intervals
 
 Chart_National_CI <- Indicator_CI(design_object = Finscope_design, group_name = "geography", group_value = "Zambia")
 
 write.csv(Chart_National_CI, file.path(output_dir, "Chart_National_CI.csv"), row.names = FALSE)
 
 