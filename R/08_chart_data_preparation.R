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
 
 if (length(missing_vars) > 0) {stop("The following required variables are missing: ",
     paste(missing_vars, collapse = ", "))}
 
 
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
                                          levels = expected_categories),
                                         
                                          Overall_inclusion = as.numeric(inclusion_category != "Neither"),
                                         
                                          Formal_inclusion = as.numeric(inclusion_category %in% c("Formal and Informal", "Formal only")),
                                          
                                          Informal_inclusion = as.numeric(inclusion_category %in% c("Formal and Informal", "Informal only")),
                                                                          
                                          Financial_exclusion = as.numeric(inclusion_category == "Neither"),
          
                                          Age_group = cut(B1_5, breaks = c(15, 25, 35, 45, 55, 65, 75, 85, 95, 100),
                                                          right = FALSE, include.lowest = TRUE,
                                                          labels = c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74",
                                                                     "75-84", "85-94", "95-99")),
                                
          
                                          Province = recode(as.character(haven::zap_labels(Province)), "1" = "Central", "2" = "Copperbelt","3" = "Eastern", 
                                                            "4" = "Luapula", "5" = "Lusaka", "6" = "Muchinga",
                                                            "7" = "Northern", "8" = "North Western", "9" = "Southern","10" = "Western",
                                                            .default = NA_character_))
# Recreate the survey design
 
 Finscope_design <- svydesign(ids = ~Cluster, weights = ~Final_Indivi_weight, data = Finscope_EDA, nest = TRUE)
 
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
   Result$group_value <- as.character(group_value)
   
   Result %>% mutate( across(c(Estimate, Standard_error, Lower_95, Upper_95),
                             ~ .x * 100)) %>% select(group_variable, group_value, Indicator, Estimate, Standard_error, Lower_95, Upper_95)}
 
 # National confidence intervals
 
 Chart_National_CI <- Indicator_CI(design_object = Finscope_design, group_name = "geography", group_value = "Zambia")
 
 write.csv(Chart_National_CI, file.path(output_dir, "Chart_National_CI.csv"), row.names = FALSE)
 
 # Residence confidence intervals
 
 residence_values <- na.omit(unique(as.character(Finscope_EDA$residence)))
 
 Chart_residence_CI <- bind_rows(lapply(residence_values, function(value) {
                                  subgroup_design <- subset(Finscope_design, get("residence") == value)
                                  
                                  Indicator_CI(subgroup_design, "residence", value)}))
 
 write.csv(Chart_residence_CI, file.path(output_dir, "Chart_residence_CI.csv"), row.names = FALSE)
 
 # Sex confidence interval
 
 sex_values <- na.omit(unique(as.character(Finscope_EDA$sex)))
 
 Chart_sex_CI <- bind_rows(lapply(sex_values, function(value) {
   subgroup_design <- subset(Finscope_design, get("sex") == value)
   
   Indicator_CI(subgroup_design, "sex", value)}))
 
 write.csv(Chart_sex_CI, file.path(output_dir, "Chart_sex_CI.csv"), row.names = FALSE)
 
 # Provincial confidence interval
 
 Province_values <- na.omit(unique(as.character(Finscope_EDA$Province)))
 
 Chart_province_CI <- bind_rows(lapply(Province_values, function(value) {
   subgroup_design <- subset(Finscope_design, get("Province") == value)
   
   Indicator_CI(subgroup_design, "Province", value)}))
 
 write.csv(Chart_province_CI, file.path(output_dir, "Chart_province_CI.csv"), row.names = FALSE)

 
 # Weighted distribution age, residence and inclusion category
 
 Age_weighted <- svytable(~Age_group + inclusion_category + residence, design = Finscope_design)
 
 Chart_age_distribution <- as.data.frame(Age_weighted)
 
 names(Chart_age_distribution) <- c("Age_group", "inclusion_category", "residence", "weighted_population")
 
 Chart_age_distribution <- Chart_age_distribution %>% group_by(inclusion_category, residence) %>%
                                                mutate(percentage_within_inclusion_residence = 
                                                         weighted_population / sum(weighted_population) * 100) %>%
                              ungroup() %>% group_by(Age_group, residence) %>% mutate(percentage_within_age_residence = 
                                                                           weighted_population / sum(weighted_population) * 100) %>%
                              ungroup()
 write.csv(Chart_age_distribution, file.path(output_dir, "Chart_age_distribution.csv"), row.names = FALSE)
 
 # Weighted age quartiles
 
 aged_groups <- Finscope_EDA %>% distinct(inclusion_category, residence) %>% filter(!is.na(inclusion_category),!is.na(residence))
 
 make_age_quartiles <- function(category_value, residence_value) {
                        subgroup_design <- subset(Finscope_design,inclusion_category == category_value &
                                                  residence == residence_value)
                        
                        quantile_estimates <- svyquantile(~B1_5, design = subgroup_design,
                                                            quantiles = c(0.25, 0.50, 0.75),
                                                            CI = FALSE, na.rm = TRUE)
                        
                        quartile_values <-as.numeric(coef(quantile_estimates))
                        
                        if(length(quartile_values) != 3) {
                          stop("Could not extract the three age quartiles for: ",
                               category_value, " / ", residence_value)
                        }
                        
                        data.frame(inclusion_category = as.character(category_value),
                                   residence = as.character(residence_value),
                                   q1_age = quartile_values[1],
                                   median_age = quartile_values[2],
                                   q3_age = quartile_values[3],
                                   interquartile_range = quartile_values[3] - quartile_values[1])
                        
                        } 
 
 Chart_age_quartiles <- bind_rows(lapply(seq_len(nrow(aged_groups)), function(i){
                        make_age_quartiles(as.character(aged_groups$inclusion_category[i]),
                                           as.character(aged_groups$residence[i]))
                        }))
 
 write.csv(Chart_age_quartiles, file.path(output_dir, "Chart_age_quartiles.csv"), row.names = FALSE)
 
 
 # Basic output checks
 
 cat("\n--- OUTPUT VALIDATION ---\n")
 
 cat("Age distribution rows:", nrow(Chart_age_distribution),"\n")
 
 cat("Age quantile rows:", nrow(Chart_age_quartiles),"\n")
 
 cat("National CI rows:", nrow(Chart_National_CI),"\n")
 
 cat("Residence CI rows:", nrow(Chart_residence_CI),"\n")
 
 cat("Sex CI rows:", nrow(Chart_sex_CI),"\n")
 
 cat("Province CI rows:",nrow(Chart_province_CI),"\n")
 
 cat("\nFiles written to:\n", output_dir, "\n")
 
 cat("\nScript 08 completed. Review the exported tables before importing them into Power BI.\n")
 
 
                                                                                                    