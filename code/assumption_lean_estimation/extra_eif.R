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
  
df_eif <- data.frame(eif = results$eif)

p_eif <- ggplot(df_eif, aes(x = eif)) +
  geom_density(alpha = 0.45, linewidth = 0.8, fill = "#1E64C8", color = "#1E64C8") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.6) +
  labs(
    title = "Efficient Influence Function (EIF) - Sleep Quality",
    x = "EIF", y = "Density"
  ) +
  theme_minimal(base_size = 14)

ggsave("plots/al_eif_quality.png", plot = p_eif, width = 8, height = 5, dpi = 300, bg = "white")


results <- objects$al_duration_school_object

df_eif <- data.frame(eif = results$eif)

p_eif <- ggplot(df_eif, aes(x = eif)) +
  geom_density(alpha = 0.45, linewidth = 0.8, fill = "#1E64C8", color = "#1E64C8") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.6) +
  labs(
    title = "Efficient Influence Function (EIF) - Sleep Duration on School Days",
    x = "EIF", y = "Density"
  ) +
  theme_minimal(base_size = 14)

ggsave("plots/al_eif_duration_school.png", plot = p_eif, width = 8, height = 5, dpi = 300, bg = "white")


results <- objects$al_duration_weekend_object

df_eif <- data.frame(eif = results$eif)

p_eif <- ggplot(df_eif, aes(x = eif)) +
  geom_density(alpha = 0.45, linewidth = 0.8, fill = "#1E64C8", color = "#1E64C8") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.6) +
  labs(
    title = "Efficient Influence Function (EIF) - Sleep Duration on Weekend Days",
    x = "EIF", y = "Density"
  ) +
  theme_minimal(base_size = 14)

ggsave("plots/al_eif_duration_weekend.png", plot = p_eif, width = 8, height = 5, dpi = 300, bg = "white")
