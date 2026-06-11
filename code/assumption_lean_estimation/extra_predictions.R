library(patchwork)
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

# Plot for E[A|L]
df_A <- data.frame(observed = results$A, predicted = results$E_A_given_L)

p_A <- ggplot(df_A, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#1E64C8") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[A|L] - Sleep Quality",
    subtitle = paste0("Correlation: ", round(cor(results$A, results$E_A_given_L), 3)),
    x = "Predicted E[A|L]", y = "Observed A"
  ) +
  theme_minimal(base_size = 14)

# Plot for E[Y|L]
df_Y <- data.frame(observed = results$Y, predicted = results$E_Y_given_L)

p_Y <- ggplot(df_Y, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#E85D26") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[Y|L] - Sleep Quality",
    subtitle = paste0("Correlation: ", round(cor(results$Y, results$E_Y_given_L), 3)),
    x = "Predicted E[Y|L]", y = "Observed Y"
  ) +
  theme_minimal(base_size = 14)

combined_fit <- p_A + p_Y
ggsave("plots/al_fit_quality.png", plot = combined_fit, width = 16, height = 6, dpi = 300, bg = "white")


results <- objects$al_duration_school_object

# Plot for E[A|L]
df_A <- data.frame(observed = results$A, predicted = results$E_A_given_L)

p_A <- ggplot(df_A, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#1E64C8") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[A|L] - Sleep Duration on School Days",
    subtitle = paste0("Correlation: ", round(cor(results$A, results$E_A_given_L), 3)),
    x = "Predicted E[A|L]", y = "Observed A"
  ) +
  theme_minimal(base_size = 14)

# Plot for E[Y|L]
df_Y <- data.frame(observed = results$Y, predicted = results$E_Y_given_L)

p_Y <- ggplot(df_Y, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#E85D26") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[Y|L] - Sleep Duration on School Days",
    subtitle = paste0("Correlation: ", round(cor(results$Y, results$E_Y_given_L), 3)),
    x = "Predicted E[Y|L]", y = "Observed Y"
  ) +
  theme_minimal(base_size = 14)

combined_fit <- p_A + p_Y
ggsave("plots/al_fit_duration_school.png", plot = combined_fit, width = 16, height = 6, dpi = 300, bg = "white")


results <- objects$al_duration_weekend_object

# Plot for E[A|L]
df_A <- data.frame(observed = results$A, predicted = results$E_A_given_L)

p_A <- ggplot(df_A, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#1E64C8") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[A|L] - Sleep Duration on Weekend Days",
    subtitle = paste0("Correlation: ", round(cor(results$A, results$E_A_given_L), 3)),
    x = "Predicted E[A|L]", y = "Observed A"
  ) +
  theme_minimal(base_size = 14)

# Plot for E[Y|L]
df_Y <- data.frame(observed = results$Y, predicted = results$E_Y_given_L)

p_Y <- ggplot(df_Y, aes(x = predicted, y = observed)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#E85D26") +
  geom_abline(slope = 1, intercept = 0, color = "red", linewidth = 0.8) +
  labs(
    title = "Predicted vs. Observed: E[Y|L] - Sleep Duration on Weekend Days",
    subtitle = paste0("Correlation: ", round(cor(results$Y, results$E_Y_given_L), 3)),
    x = "Predicted E[Y|L]", y = "Observed Y"
  ) +
  theme_minimal(base_size = 14)

combined_fit <- p_A + p_Y
ggsave("plots/al_fit_duration_weekend.png", plot = combined_fit, width = 16, height = 6, dpi = 300, bg = "white")