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
library(npcausal)


source("categorical_labels.R")

set.seed(123)

data <- read_sav("FINAL_DATA.sav")

data <- data %>%
  select(sleep_duration_weekend, schoolstart_minutes_past_8,
         education_type, urbanicity_school,
         educational_network, school_poverty_level,
         gender, age, parental_education_level,
         parental_employment, family_affluence_scale)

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

L <- data %>% select(-sleep_duration_weekend, -schoolstart_minutes_past_8)

Y <- data$sleep_duration_weekend


##### RESULT #####


result <- ctseff(Y, A, L,  bw.seq = seq(10, 50, length.out = 20), sl.lib = SL.library)

# save the object
saveRDS(result, file = "curve_duration_weekend_result.rds")

# extra logs
print("Object saved")


#################################################