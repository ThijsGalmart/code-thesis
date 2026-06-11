library(ggplot2)
library(dplyr)
library(haven)
library(tidyverse)
library(stringr)
library(patchwork)

source("categorical_labels.R")

set.seed(123)

data <- read_sav("FINAL_DATA.sav")

data <- data %>% select(-school_id, -class_id)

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

##### PLOTTING #####

filemap <- "lmtp/lmtp_objects"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))

plot_eif_lmtp <- function(fit, data, cutoff = 30, policy_name = "") {
  
  eif <- fit$estimate@eif - mean(fit$estimate@eif)
  
  label_lte <- sprintf("Start \u2264 8:%02d", cutoff)
  label_gt  <- sprintf("Start > 8:%02d", cutoff)
  
  group_var <- as.integer(data$schoolstart_minutes_past_8 > cutoff)
  
  df <- data.frame(
    eif   = eif,
    group = factor(group_var, levels = c(0, 1), labels = c(label_lte, label_gt))
  )
  
  group_colors <- setNames(c("#1E64C8", "#E85D26"), c(label_lte, label_gt))
  
  p <- ggplot(df, aes(x = eif, fill = group, color = group)) +
    geom_density(alpha = 0.45, linewidth = 0.8) +
    scale_fill_manual(
      values = group_colors,
      name   = "School start time"
    ) +
    scale_color_manual(
      values = group_colors,
      name   = "School start time"
    ) +
    geom_vline(xintercept = 0, linetype = "dashed", 
               color = "grey40", linewidth = 0.6) +
    labs(
      title    = "Efficient Influence Function (EIF)",
      subtitle = policy_name,
      x        = "EIF",
      y        = "Density"
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
  
  return(p)
}

p_eif_1 <- plot_eif_lmtp(objects$sdr_duration_weekend_1, data, cutoff = 30, policy_name = "Adding 30 min if in range")
p_eif_2 <- plot_eif_lmtp(objects$sdr_duration_weekend_2, data, cutoff = 50, policy_name = "Adding 10 min if in range")
p_eif_3 <- plot_eif_lmtp(objects$sdr_duration_weekend_3, data, cutoff = 55, policy_name = "Adding 5 min if in range")
p_eif_4 <- plot_eif_lmtp(objects$sdr_duration_weekend_4, data, cutoff = 30, policy_name = "Earlier than 8:30 to 8:30")

combined_eif <- p_eif_1 + p_eif_2 + p_eif_3 + p_eif_4 + plot_layout(ncol = 2)

ggsave("plots/duration_weekend_EIF_plots.png", plot = combined_eif, width = 12, height = 12, dpi = 300, bg = "white")


plot_weights_lmtp <- function(fit, data, cutoff = 30, policy_name = "") {
  
  weights <- fit$density_ratios
  
  label_lte <- sprintf("Start \u2264 8:%02d", cutoff)
  label_gt  <- sprintf("Start > 8:%02d", cutoff)
  
  group_var <- as.integer(data$schoolstart_minutes_past_8 > cutoff)
  
  df <- data.frame(
    weights = weights,
    group   = factor(group_var, levels = c(0, 1), labels = c(label_lte, label_gt))
  )
  
  group_colors <- setNames(c("#1E64C8", "#E85D26"), c(label_lte, label_gt))
  
  p <- ggplot(df, aes(x = weights, fill = group, color = group)) +
    geom_density(alpha = 0.45, linewidth = 0.8) +
    scale_fill_manual(
      values = group_colors,
      name   = "School start time"
    ) +
    scale_color_manual(
      values = group_colors,
      name   = "School start time"
    ) +
    geom_vline(xintercept = 1, linetype = "dashed", 
               color = "grey40", linewidth = 0.6) +
    labs(
      title    = "Density ratio weights",
      subtitle = policy_name,
      x        = "Weight",
      y        = "Density"
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
  
  return(p)
}

p_w_1 <- plot_weights_lmtp(objects$sdr_duration_weekend_1, data, cutoff = 30, policy_name = "Adding 30 min if in range")
p_w_2 <- plot_weights_lmtp(objects$sdr_duration_weekend_2, data, cutoff = 50, policy_name = "Adding 10 min if in range")
p_w_3 <- plot_weights_lmtp(objects$sdr_duration_weekend_3, data, cutoff = 55, policy_name = "Adding 5 min if in range")
p_w_4 <- plot_weights_lmtp(objects$sdr_duration_weekend_4, data, cutoff = 30, policy_name = "Earlier than 8:30 to 8:30")

combined_weights <- p_w_1 + p_w_2 + p_w_3 + p_w_4 + plot_layout(ncol = 2)

ggsave("plots/duration_weekend_Weights_plots.png", plot = combined_weights, width = 12, height = 12, dpi = 300, bg = "white")