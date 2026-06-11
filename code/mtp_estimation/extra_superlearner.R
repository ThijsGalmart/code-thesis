library(ggplot2)
library(dplyr)
library(haven)
library(tidyverse)
library(stringr)

filemap <- "lmtp/lmtp_objects"

files <- list.files(filemap, pattern = "\\.rds$", full.names = TRUE)

objects <- lapply(files, readRDS)

names(objects) <- tools::file_path_sans_ext(basename(files))

parse_lmtp_weights <- function(fits_list, obj_name) {
  if (is.null(fits_list)) return(NULL)
  
  all_weights <- list()
  
  for (f in seq_along(fits_list)) {
    time_list <- fits_list[[f]]
    
    for (t in seq_along(time_list)) {
      w <- time_list[[t]]
      
      if (is.numeric(w) && !is.null(names(w))) {
        df <- data.frame(
          object = obj_name,
          fold = f,
          learner = names(w),
          weight = as.numeric(w),
          stringsAsFactors = FALSE
        )
        all_weights[[length(all_weights) + 1]] <- df
      }
    }
  }
  
  if (length(all_weights) > 0) return(bind_rows(all_weights))
  return(NULL)
}

sdr_names <- names(objects)[str_detect(names(objects), "^sdr")]

m_weights_list <- list()
r_weights_list <- list()

for (obj_name in sdr_names) {
  
  obj <- objects[[obj_name]]
  
  m_df <- parse_lmtp_weights(obj$fits_m, obj_name)
  if (!is.null(m_df)) m_weights_list[[length(m_weights_list) + 1]] <- m_df
  
  r_df <- parse_lmtp_weights(obj$fits_r, obj_name)
  if (!is.null(r_df)) r_weights_list[[length(r_weights_list) + 1]] <- r_df
}

if (length(m_weights_list) > 0) {
  table_fits_m <- bind_rows(m_weights_list) %>%
    group_by(object, learner) %>%
    summarise(average_weight = mean(weight, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = learner, values_from = average_weight) %>%
    arrange(object)
  
  print(table_fits_m)
}

if (length(r_weights_list) > 0) {
  table_fits_r <- bind_rows(r_weights_list) %>%
    group_by(object, learner) %>%
    summarise(average_weight = mean(weight, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = learner, values_from = average_weight) %>%
    arrange(object)
  
  print(table_fits_r)
}