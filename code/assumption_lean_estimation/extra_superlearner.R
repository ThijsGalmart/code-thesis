library(tidyverse)
library(ggplot2)
library(dplyr)
library(haven)
library(stringr)

filemap <- "assumption_lean_estimation/al_objects"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))

results <- objects$al_quality_object

# E[A|L]
weights_A_df <- bind_rows(lapply(seq_along(results$sl_weights_A), function(k) {
  w <- results$sl_weights_A[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[A|L] ---\n")
print(weights_A_df)

# E[Y|L]
weights_Y_df <- bind_rows(lapply(seq_along(results$sl_weights_Y), function(k) {
  w <- results$sl_weights_Y[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[Y|L] ---\n")
print(weights_Y_df)


results <- objects$al_duration_school_object

# E[A|L]
weights_A_df <- bind_rows(lapply(seq_along(results$sl_weights_A), function(k) {
  w <- results$sl_weights_A[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[A|L] ---\n")
print(weights_A_df)

# E[Y|L]
weights_Y_df <- bind_rows(lapply(seq_along(results$sl_weights_Y), function(k) {
  w <- results$sl_weights_Y[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[Y|L] ---\n")
print(weights_Y_df)


results <- objects$al_duration_weekend_object

# E[A|L]
weights_A_df <- bind_rows(lapply(seq_along(results$sl_weights_A), function(k) {
  w <- results$sl_weights_A[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[A|L] ---\n")
print(weights_A_df)

# E[Y|L]
weights_Y_df <- bind_rows(lapply(seq_along(results$sl_weights_Y), function(k) {
  w <- results$sl_weights_Y[[k]]
  data.frame(fold = k, learner = names(w), weight = as.numeric(w))
})) %>%
  group_by(learner) %>%
  summarise(average_weight = round(mean(weight, na.rm = TRUE), 3))

cat("--- SuperLearner weights: E[Y|L] ---\n")
print(weights_Y_df)
