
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
library(lmtp)
library(ife)


source("categorical_labels.R")

set.seed(123)

data <- read_sav("FINAL_DATA.sav")

data <- data %>%
  select(sleep_duration_weekend, schoolstart_minutes_past_8,
         education_type, urbanicity_school,
         educational_network, school_poverty_level,
         gender, age, parental_education_level,
         parental_employment, family_affluence_scale,
         class_id)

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

L <- data %>% select(-sleep_duration_weekend, -schoolstart_minutes_past_8, -class_id)

Y <- data$sleep_duration_weekend

cluster_id <- data$class_id

ife_Y <- ife(
  mean(Y),
  eif = Y - mean(Y),
  id = as.character(cluster_id)
)


##### RESULT #####


policy <- function(data, x) {
  ifelse(data[[x]] <= 30, data[[x]] + 30, data[[x]])
}

data <- data.frame(
  Y = Y,
  A = A,
  cluster_id = cluster_id,
  L
)

sdr_duration_weekend_1 <- lmtp_sdr(
  data = data,
  trt = "A",
  outcome = "Y",
  baseline = colnames(L),
  shift = policy,
  mtp = TRUE,
  outcome_type = "continuous",
  id = "cluster_id",
  learners_outcome = SL.library,
  learners_trt = SL.library,
  folds = 5
)

print("duration_weekend lmtp result + 30 capped at 9")

print(sdr_duration_weekend_1$estimate - ife_Y)

mean(Y)

# save the object
saveRDS(sdr_duration_weekend_1, file = "sdr_duration_weekend_1.rds")


###################


policy <- function(data, x) {
  ifelse(data[[x]] <= 50, data[[x]] + 10, data[[x]])
}

data <- data.frame(
  Y = Y,
  A = A,
  cluster_id = cluster_id,
  L
)

sdr_duration_weekend_2 <- lmtp_sdr(
  data = data,
  trt = "A",
  outcome = "Y",
  baseline = colnames(L),
  shift = policy,
  mtp = TRUE,
  outcome_type = "continuous",
  id = "cluster_id",
  learners_outcome = SL.library,
  learners_trt = SL.library,
  folds = 5
)

print("duration_weekend lmtp result + 10 capped at 9")

print(sdr_duration_weekend_2$estimate - ife_Y)

mean(Y)

# save the object
saveRDS(sdr_duration_weekend_2, file = "sdr_duration_weekend_2.rds")


###################


policy <- function(data, x) {
  ifelse(data[[x]] <= 55, data[[x]] + 5, data[[x]])
}

data <- data.frame(
  Y = Y,
  A = A,
  cluster_id = cluster_id,
  L
)

sdr_duration_weekend_3 <- lmtp_sdr(
  data = data,
  trt = "A",
  outcome = "Y",
  baseline = colnames(L),
  shift = policy,
  mtp = TRUE,
  outcome_type = "continuous",
  id = "cluster_id",
  learners_outcome = SL.library,
  learners_trt = SL.library,
  folds = 5
)

print("duration_weekend lmtp result + 5 capped at 9")

print(sdr_duration_weekend_3$estimate - ife_Y)

mean(Y)

# save the object
saveRDS(sdr_duration_weekend_3, file = "sdr_duration_weekend_3.rds")


###################


policy <- function(data, x) {
  pmax(data[[x]], 30)
}

data <- data.frame(
  Y = Y,
  A = A,
  cluster_id = cluster_id,
  L
)

sdr_duration_weekend_4 <- lmtp_sdr(
  data = data,
  trt = "A",
  outcome = "Y",
  baseline = colnames(L),
  shift = policy,
  mtp = TRUE,
  outcome_type = "continuous",
  id = "cluster_id",
  learners_outcome = SL.library,
  learners_trt = SL.library,
  folds = 5
)

print("duration_weekend lmtp result 30 if < 30")

print(sdr_duration_weekend_4$estimate - ife_Y)

# save the object
saveRDS(sdr_duration_weekend_4, file = "sdr_duration_weekend_4.rds")


#################################################