library(haven)
library(tidyverse)
library(ggplot2)
library(stringr)
library(broom)
library(ggeffects)
library(dplyr)

set.seed(123)

# 1. DATA PREPARATION
source("categorical_labels.R")
data <- read_sav("FINAL_DATA.sav")

data <- data %>% select(-school_id, -class_id, -sleep_quality, -sleep_duration_school, -sleep_duration_weekend)

data <- data %>%
  mutate(
    education_type = factor(education_type, levels = labels$education_type, labels = names(labels$education_type)),
    educational_network = factor(educational_network, levels = labels$educational_network, labels = names(labels$educational_network)),
    gender = factor(gender, levels = labels$gender, labels = names(labels$gender)),
    parental_education_level = factor(parental_education_level, levels = labels$parental_education_level, labels = names(labels$parental_education_level)),
    parental_employment = factor(parental_employment, levels = labels$parental_employment, labels = names(labels$parental_employment))
  )

data_logistic <- data %>% 
  mutate(past_30 = as.integer(schoolstart_minutes_past_8 > 30)) %>%
  select(-schoolstart_minutes_past_8)

# 2. BIVARIATE ANALYSIS (T-tests & Chi-square)

continuous_vars <- c("age", "urbanicity_school", "school_poverty_level", "family_affluence_scale")

t_test_results <- lapply(continuous_vars, function(var) {
  test <- t.test(data_logistic[[var]] ~ data_logistic$past_30)
  
  mean_diff <- test$estimate[1] - test$estimate[2]
  
  ci_lower <- round(test$conf.int[1], 3)
  ci_upper <- round(test$conf.int[2], 3)
  ci_string <- paste0("[", ci_lower, ", ", ci_upper, "]")
  
  data.frame(
    Covariate = var,
    Test_Type = "T-test",
    Mean_Difference = round(mean_diff, 3), 
    `95%_CI` = ci_string,
    P_Value = signif(test$p.value, 3)
  )
}) %>% bind_rows()

# Fisher's exact tests for categorical covariates
categorical_vars <- c(
  "education_type",
  "educational_network",
  "gender",
  "parental_education_level",
  "parental_employment"
)

fisher_results <- lapply(categorical_vars, function(var) {
  tab <- table(data_logistic[[var]], data_logistic$past_30)
  test <- fisher.test(tab, simulate.p.value = TRUE, B = 100000)
  
  data.frame(
    Covariate = var,
    Test_Type = "Fisher (Monte Carlo)",
    Mean_Difference = NA,
    `95%_CI` = NA,
    P_Value = signif(test$p.value, 3)
  )
}) %>% bind_rows()

bivariate_table <- bind_rows(t_test_results, fisher_results)

print(bivariate_table)


# 3. LOGISTIC REGRESSION
model <- glm(past_30 ~ ., data = data_logistic, family = binomial())
summary(model)

