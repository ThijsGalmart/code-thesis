library(ggplot2)
library(dplyr)
library(tidyr)


compare_eif <- function(eif_obj1, eif_obj2, label1 = "Method 1", label2 = "Method 2") {
  
  var_ratio <- var(eif1) / var(eif2)
  iqr_ratio <- IQR(eif1) / IQR(eif2)
  
  cat("Variance ratio (", label1, "/", label2, ") = ", round(var_ratio, 3), "\n", sep = "")
  cat("IQR ratio      (", label1, "/", label2, ") = ", round(iqr_ratio, 3), "\n", sep = "")
  
  df <- data.frame(
    EIF = c(eif1, eif2),
    Method = rep(c(label1, label2), times = c(length(eif1), length(eif2)))
  )

  p <- ggplot(df, aes(x = EIF, color = Method, fill = Method)) +
    geom_density(alpha = 0.3, size = 1.2) +
    scale_color_manual(values = setNames(c("#1f77b4", "#ff7f0e"), c(label1, label2))) +
    scale_fill_manual(values = setNames(c("#1f77b4", "#ff7f0e"), c(label1, label2))) +
    labs(
      title = paste("EIF Density Comparison:", label1, "vs", label2),
      x = "EIF values",
      y = "Density",
      color = "Method",
      fill = "Method"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "top",
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
  
  return(p)
}


#### QUALITY ####

filemap <- "packages_comparison/quality"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))


eif1 <- objects$quality_fit_1_tx$estimate@eif - objects$quality_fit_1_tx$estimate@x
eif2 <- objects$quality_result_1$eif

compare_eif(eif1, eif2, label1 = "LMTP 1", label2 = "TXshift 1")



eif1 <- objects$quality_fit_5_tx$estimate@eif - objects$quality_fit_5_tx$estimate@x
eif2 <- objects$quality_result_5$eif

compare_eif(eif1, eif2, label1 = "LMTP 5", label2 = "TXshift 5")



eif1 <- objects$quality_fit_10_tx$estimate@eif - objects$quality_fit_10_tx$estimate@x
eif2 <- objects$quality_result_10$eif

compare_eif(eif1, eif2, label1 = "LMTP 10", label2 = "TXshift 10")



eif1 <- objects$quality_fit_30_tx$estimate@eif - objects$quality_fit_30_tx$estimate@x
eif2 <- objects$quality_result_30$eif

compare_eif(eif1, eif2, label1 = "LMTP 30", label2 = "TXshift 30")

###################

#### DURATION SCHOOL ####

filemap <- "packages_comparison/duration_school"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))


eif1 <- objects$duration_school_fit_1_tx$estimate@eif - objects$duration_school_fit_1_tx$estimate@x
eif2 <- objects$duration_school_result_1$eif

compare_eif(eif1, eif2, label1 = "LMTP 1", label2 = "TXshift 1")



eif1 <- objects$duration_school_fit_5_tx$estimate@eif - objects$duration_school_fit_5_tx$estimate@x
eif2 <- objects$duration_school_result_5$eif

compare_eif(eif1, eif2, label1 = "LMTP 5", label2 = "TXshift 5")



eif1 <- objects$duration_school_fit_10_tx$estimate@eif - objects$duration_school_fit_10_tx$estimate@x
eif2 <- objects$duration_school_result_10$eif

compare_eif(eif1, eif2, label1 = "LMTP 10", label2 = "TXshift 10")



eif1 <- objects$duration_school_fit_30_tx$estimate@eif - objects$duration_school_fit_30_tx$estimate@x
eif2 <- objects$duration_school_result_30$eif

compare_eif(eif1, eif2, label1 = "LMTP 30", label2 = "TXshift 30")

###################

#### DURATION WEEKEND ####

filemap <- "packages_comparison/duration_weekend"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))


eif1 <- objects$duration_weekend_fit_1_tx$estimate@eif - objects$duration_weekend_fit_1_tx$estimate@x
eif2 <- objects$duration_weekend_result_1$eif

compare_eif(eif1, eif2, label1 = "LMTP 1", label2 = "TXshift 1")



eif1 <- objects$duration_weekend_fit_5_tx$estimate@eif - objects$duration_weekend_fit_5_tx$estimate@x
eif2 <- objects$duration_weekend_result_5$eif

compare_eif(eif1, eif2, label1 = "LMTP 5", label2 = "TXshift 5")



eif1 <- objects$duration_weekend_fit_10_tx$estimate@eif - objects$duration_weekend_fit_10_tx$estimate@x
eif2 <- objects$duration_weekend_result_10$eif

compare_eif(eif1, eif2, label1 = "LMTP 10", label2 = "TXshift 10")



eif1 <- objects$duration_weekend_fit_30_tx$estimate@eif - objects$duration_weekend_fit_30_tx$estimate@x
eif2 <- objects$duration_weekend_result_30$eif

compare_eif(eif1, eif2, label1 = "LMTP 30", label2 = "TXshift 30")

###################
