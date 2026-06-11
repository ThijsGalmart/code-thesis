
.libPaths(c("~/R", .libPaths()))

library(haven)
library(tidyverse)
library(SuperLearner)
library(earth)
library(ranger)
library(sandwich)
library(lmtest)
library(caret)
library(fastDummies)

source("assumption_lean_estimator.R")

source("categorical_labels.R")

set.seed(123)

data <- read_sav("FINAL_DATA.sav")

data <- data %>%
  select(sleep_duration_weekend, schoolstart_minutes_past_8,
         education_type, urbanicity_school,
         educational_network, school_poverty_level,
         gender, age, parental_education_level,
         parental_employment, family_affluence_scale,
         class_id, school_id)

data <- data %>%
  mutate(
    education_type = factor(
      education_type,
      levels = labels$education_type,
      labels = names(labels$education_type)
    ),
    educational_network = factor(
      educational_network,
      levels = labels$educational_network,
      labels = names(labels$educational_network)
    ),
    gender = factor(
      gender,
      levels = labels$gender,
      labels = names(labels$gender)
    ),
    parental_education_level = factor(
      parental_education_level,
      levels = labels$parental_education_level,
      labels = names(labels$parental_education_level)
    ),
    parental_employment = factor(
      parental_employment,
      levels = labels$parental_employment,
      labels = names(labels$parental_employment)
    )
  )

data <- data %>%
  dummy_cols(select_columns = c(
    "education_type",
    "educational_network",
    "gender",
    "parental_education_level",
    "parental_employment"
  ), 
  remove_first_dummy = TRUE,
  remove_selected_columns = TRUE)

names(data) <- gsub("[^A-Za-z0-9_]", "_", names(data))


##### ANALYSIS #####


SL.library <- c("SL.earth","SL.gam","SL.glm","SL.glmnet",
                "SL.glm.interaction","SL.mean","SL.ranger")

A <- data$schoolstart_minutes_past_8

L <- data %>% select(-sleep_duration_weekend, -schoolstart_minutes_past_8, -class_id, -school_id)

Y <- data$sleep_duration_weekend

cluster_id <- data$class_id

clusters <- data.frame(class = data$class_id, school = data$school_id)


##### RESULT #####


# Run the estimator
results <- assumption_lean_estimator(Y, A, L, SL.library, V = 5, main_cluster = cluster_id, multi_cluster = clusters)
saveRDS(results, "al_duration_weekend_object.rds")

# Print results
print("Sleep duration_weekend:")
print(paste("Estimate:", results$beta))
print(paste("Standard Error:", results$se_beta))
print(paste("Standard Error Corrected for Clusters:", results$main_cluster_se_beta))
print(paste("Standard Error Corrected for Multiple Clusters:", results$multi_cluster_se_beta))


# Compare with school_id as main cluster
results_school <- assumption_lean_estimator(Y, A, L, SL.library, V = 5, main_cluster = data$school_id)
print(paste("Standard Error Corrected for Clusters:", results_school$main_cluster_se_beta))


#################################################