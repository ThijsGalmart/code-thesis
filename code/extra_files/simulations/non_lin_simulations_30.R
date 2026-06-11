
.libPaths(c("~/R", .libPaths()))

library(haven)
library(tidyverse)
library(SuperLearner)
library(earth)
library(ranger)
library(sandwich)
library(lmtest)
library(caret)
library(txshift)
library(sl3)
library(lmtp)


#########################

##### PREPARATIONS #####

set.seed(123)

N <- 300
M <- 100

lrn_glm <- Lrnr_glm$new()
lrn_ranger <- Lrnr_ranger$new()

stack <- Stack$new(lrn_glm, lrn_ranger)
sl <- Lrnr_sl$new(learners = stack, metalearner = Lrnr_nnls$new())

SL.library <- c("SL.glm", "SL.ranger")

policy <- function(data, x) {
  data[[x]] + 30
}

results_df <- data.frame()


#########################

##### SIMULATION #####

simulate_data_nonlinear <- function(n, tau = 1, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  L1 <- rbinom(n, 1, 0.5)
  L2 <- rnorm(n, 0, 1)
  L3 <- rpois(n, 2)
  
  mu_A <- 0.7 * L1 + 0.6 * sin(L2) + 0.3 * (L3 - 2)^2
  sd_A <- 0.5 + 0.3 * abs(L2)
  A    <- mu_A + sd_A * rnorm(n)
  
  mu_Y <- tau * A +
    0.5 * A^2 +
    1.2 * L1 +
    0.8 * L2 +
    0.4 * log(L3 + 1) +
    0.7 * A * L1
  
  sd_Y <- 1 + 0.2 * L3
  Y    <- mu_Y + sd_Y * rnorm(n)
  
  data.frame(Y = Y, A = A, L1 = L1, L2 = L2, L3 = L3)
}

for (m in 1:M) {
  
  data <- simulate_data_nonlinear(N)
  
  L <- data[, grepl("^L[0-9]+$", names(data)), drop = FALSE]
  A <- data$A
  Y <- data$Y
  
  tx <- txshift(
    W = L,
    A = A,
    Y = Y,
    delta = 30,
    estimator = "tmle",
    g_exp_fit_args = list(
      fit_type = "sl",
      sl_learners_density = sl
    ),
    Q_fit_args = list(
      fit_type = "sl",
      sl_learners = sl
    )
  )
  
  tx_est <- tx$psi
  tx_se  <- sd(tx$eif)/sqrt(N)
  
  lm <- lmtp_tmle(
    data = data,
    trt = "A",
    outcome = "Y",
    baseline = colnames(L),
    shift = policy,
    mtp = TRUE,
    outcome_type = "continuous",
    learners_outcome = SL.library,
    learners_trt = SL.library,
    folds = 5
  )
  
  lm_est <- lm$estimate@x
  lm_se <- lm$estimate@std_error
  
  results_df <- rbind(
    results_df,
    data.frame(
      sim = m,
      txshift_est = tx_est,
      txshift_se = tx_se,
      lmtp_est = lm_est,
      lmtp_se = lm_se,
      mean_Y = mean(Y),
      txshift_bias = tx_est - mean(Y),
      lmtp_bias = lm_est - mean(Y)
    )
  )
}


#########################

##### RESULTS #####

results_df %>%
  summarise(
    tx_meanest = mean(txshift_est),
    tx_sd = sd(txshift_est),
    tx_meanse = mean(txshift_se),
    tx_bias = mean(txshift_bias),
    tx_rmse = sqrt(mean(txshift_bias^2)),
    
    lmtp_meanest = mean(lmtp_est),
    lmtp_sd = sd(lmtp_est),
    lmtp_meanse = mean(lmtp_se),
    lmtp_bias = mean(lmtp_bias),
    lmtp_rmse = sqrt(mean(lmtp_bias^2))
  ) %>%
  pivot_longer(everything(),
               names_to = c("method", ".value"),
               names_sep = "_")


#########################