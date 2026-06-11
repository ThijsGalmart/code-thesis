library(haven)
library(tidyverse)
library(ggplot2)
library(stringr)

source("categorical_labels.R")

set.seed(123)

data <- read_sav("FINAL_DATA.sav")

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


##### DISTRIBUTIONS #####

plot_histogram <- function(x, name, bins, time_axis = FALSE,
                           xmin = NULL, xmax = NULL, x_break_by = NULL) {
  
  dataframe <- data.frame(x = x)
  
  if (!is.null(xmin) & !is.null(xmax)) {
    hist_breaks <- seq(xmin, xmax, length.out = bins + 1)
  } else {
    hist_breaks <- NULL
  }
  
  p <- ggplot(dataframe, aes(x = x)) +
    geom_histogram(
      breaks = hist_breaks,
      bins = if (is.null(hist_breaks)) bins else NULL,
      fill = "#1E64C8",
      color = "black",
      alpha = 1
    ) +
    labs(
      x = name,
      y = "Frequency",
      title = paste("Distribution of", name)
    ) +
    theme_minimal()
  
  if (!is.null(x_break_by) & !is.null(xmin) & !is.null(xmax)) {
    
    breaks_seq <- seq(xmin, xmax, by = x_break_by)
    
    if (time_axis) {
      p <- p +
        scale_x_continuous(
          breaks = breaks_seq,
          labels = function(x) {
            sprintf("%02d:%02d", 8 + x %/% 60, x %% 60)
          }
        )
    } else {
      p <- p +
        scale_x_continuous(
          breaks = breaks_seq
        )
    }
  }
  
  return(p)
}

plot_bar <- function(x, name) {
  dataframe <- data.frame(x = x)
  
  ggplot(dataframe, aes(x = x)) +
    geom_bar(
      fill = "#1E64C8",
      color = "black",
      alpha = 1
    ) +
    scale_x_discrete(
      labels = function(x) str_wrap(x, width = 15)
    ) +
    labs(
      x = name,
      y = "Frequency",
      title = paste("Distribution of", name)
    ) +
    theme_minimal()
}


#### SLEEP QUALITY ####

plot_histogram(data$sleep_quality, "Sleep Quality", 21, xmin = 1, xmax = 5, x_break_by = 1)

#### SLEEP DURATION SCHOOL ####

plot_histogram(data$sleep_duration_school, "Sleep Duration on School Days", 27, xmin = 3, xmax = 12, x_break_by = 1)

#### SLEEP DURATION WEEKEND ####

plot_histogram(data$sleep_duration_weekend, "Sleep Duration on Weekend Days", 33, xmin = 3, xmax = 14, x_break_by = 1)

#### SCHOOL START TIMES ####

plot_histogram(data$schoolstart_minutes_past_8, "School Start Time", 60, time_axis = TRUE, xmin = 0, xmax = 60, x_break_by = 5)

#### EDUCATION TYPE ####

plot_bar(data$education_type, "Education Type")

#### URBANICITY SCHOOL ####

plot_histogram(data$urbanicity_school, "Urbanicity School", 40, xmin = 0, xmax = 20000, x_break_by = 2000)

plot_histogram(data$urbanicity_school[data$urbanicity_school < 3000], "Urbanicity School", 30, xmin = 0, xmax = 3000, x_break_by = 200)

#### EDUCATIONAL NETWORK ####

plot_bar(data$educational_network, "Educational Network")

#### SCHOOL POVERTY LEVEL ####

plot_histogram(data$school_poverty_level, "School Poverty Level", 26, xmin = 0, xmax = 3.25, x_break_by = 0.25)

#### SEX ####

plot_bar(data$gender, "Sex")

#### AGE ####

plot_histogram(data$age, "Age", 28, xmin = 9, xmax = 23, x_break_by = 1)

#### PARENTAL EDUCATION LEVEL ####

plot_bar(data$parental_education_level, "Parental Education Level")

#### PARENTAL EMPLOYMENT ####

plot_bar(data$parental_employment, "Parental Employment")

#### FAMILY AFFLUENCE SCALE ####

plot_histogram(data$family_affluence_scale, "Family Affluence Scale", 13, xmin = 0, xmax = 13, x_break_by = 1)

#################################################