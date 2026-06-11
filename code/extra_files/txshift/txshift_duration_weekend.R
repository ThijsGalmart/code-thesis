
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
library(txshift)
library(sl3)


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


lrn_glm     <- Lrnr_glm$new()
lrn_ranger  <- Lrnr_ranger$new()

stack <- Stack$new(lrn_glm, lrn_ranger)
sl <- Lrnr_sl$new(learners = stack, metalearner = Lrnr_nnls$new())

A <- data$schoolstart_minutes_past_8

L <- data %>% select(-sleep_duration_weekend, -schoolstart_minutes_past_8)

Y <- data$sleep_duration_weekend


##### RESULT #####


result_30 <- txshift(
  W = L, A = A, Y = Y, delta = 30,
  estimator = "tmle",
  g_exp_fit_args = list(
    fit_type = "hal",
    n_bins = 3,
    lambda_seq = exp(seq(-1, -10, length = 50))
  ),
  Q_fit_args = list(
    fit_type = "sl",
    sl_learners = sl
  )
)

print("duration weekend txshift result using delta = 30")

result_30

mean(Y)

# save the object
saveRDS(result_30, file = "duration_weekend_result_30.rds")


###################


result_10 <- txshift(
  W = L, A = A, Y = Y, delta = 10,
  estimator = "tmle",
  g_exp_fit_args = list(
    fit_type = "hal",
    n_bins = 3,
    lambda_seq = exp(seq(-1, -10, length = 50))
  ),
  Q_fit_args = list(
    fit_type = "sl",
    sl_learners = sl
  )
)

print("duration weekend txshift result using delta = 10")

result_10

mean(Y)

# save the object
saveRDS(result_10, file = "duration_weekend_result_10.rds")


###################


result_5 <- txshift(
  W = L, A = A, Y = Y, delta = 5,
  estimator = "tmle",
  g_exp_fit_args = list(
    fit_type = "hal",
    n_bins = 3,
    lambda_seq = exp(seq(-1, -10, length = 50))
  ),
  Q_fit_args = list(
    fit_type = "sl",
    sl_learners = sl
  )
)

print("duration weekend txshift result using delta = 5")

result_5

mean(Y)

# save the object
saveRDS(result_5, file = "duration_weekend_result_5.rds")


###################


result_1 <- txshift(
  W = L, A = A, Y = Y, delta = 1,
  estimator = "tmle",
  g_exp_fit_args = list(
    fit_type = "hal",
    n_bins = 3,
    lambda_seq = exp(seq(-1, -10, length = 50))
  ),
  Q_fit_args = list(
    fit_type = "sl",
    sl_learners = sl
  )
)

print("duration weekend txshift result using delta = 1")

result_1

mean(Y)

# save the object
saveRDS(result_1, file = "duration_weekend_result_1.rds")


#################################################