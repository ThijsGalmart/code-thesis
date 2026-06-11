library(SuperLearner)
library(sandwich)
library(lmtest)
library(caret)
library(multiwayvcov)


# Assumption-lean Estimator

assumption_lean_estimator <- function(Y, A, L, SL.library, V = 5, main_cluster = NULL, multi_cluster = NULL) {
  
  # Create folds for cross-fitting
  N <- nrow(L)
  
  if (!is.null(main_cluster)) {
    clusters <- unique(main_cluster)
    C <- length(clusters)
    
    fold_id_cluster <- sample(rep(1:V, length.out = C))
    names(fold_id_cluster) <- clusters
    
    fold_id <- fold_id_cluster[as.character(main_cluster)]
    folds <- split(seq_len(N), fold_id)
  } else {
    folds <- caret::createFolds(1:N, k = V, returnTrain = FALSE)
  }
  
  folds
  
  # Initialize vectors to store cross-fitted predictions
  E_A_given_L <- rep(NA, N)
  E_Y_given_L <- rep(NA, N)
  
  # Storage for SuperLearner weights
  sl_weights_A <- list()
  sl_weights_Y <- list()
  
  # Cross-fitting loop for E(A|L) and E(Y|A,L)
  for (k in 1:V) {
    cat("\nFold", k, "\n")
    
    test <- folds[[k]]
    train <- setdiff(1:N, test)
    
    # Fit the Super Learner for E(A|L)
    SL_fit_A <- SuperLearner(Y = A[train], X = L[train, ],
                             SL.library = SL.library, family = gaussian())
    
    # Predict E(A|L) for the test set
    E_A_given_L[test] <- predict(SL_fit_A, newdata = L[test, ], onlySL = TRUE)$pred
    
    # Fit the Super Learner for E(Y|L)
    SL_fit_Y <- SuperLearner(Y = Y[train], X = L[train, ],
                             SL.library = SL.library, family = gaussian())
    
    # Predict E(Y|L) for the test set
    E_Y_given_L[test] <- predict(SL_fit_Y, newdata = L[test, ], onlySL = TRUE)$pred
    
    # Save weights per fold
    sl_weights_A[[k]] <- SL_fit_A$coef
    sl_weights_Y[[k]] <- SL_fit_Y$coef
  }
  
  
  # Compute the pseudo-outcome for the main effect estimand
  mu <- Y - E_Y_given_L
  
  # Calculate the residual of A
  res_A <- A - E_A_given_L
  
  # Fit the OLS and get the results
  model <- lm(mu ~ -1 + res_A)
  model_results <- coeftest(model, vcov = sandwich)
  
  # Extract beta
  beta <- model_results[1, 1]
  
  # Extract the standard error
  se_beta <- model_results[1, 2]
  
  # EIF per observation
  denominator <- mean(res_A^2)
  eif_values <- (res_A * (mu - beta * res_A)) / denominator
  
  # Return results
  results <- list(
    beta = beta,
    se_beta = se_beta
  )
  
  results$sl_weights_A    <- sl_weights_A 
  results$sl_weights_Y    <- sl_weights_Y
  results$eif             <- eif_values
  results$E_A_given_L     <- E_A_given_L
  results$E_Y_given_L     <- E_Y_given_L
  results$A               <- A
  results$Y               <- Y 
  
  if(!is.null(main_cluster)){
    
    # Extract the cluster corrected standard error
    results$main_cluster_se_beta <- sqrt(diag(vcovCL(model, cluster = main_cluster)))["res_A"]
  }
  
  if(!is.null(multi_cluster)){
    
    # Extract the multi-cluster corrected standard error
    results$multi_cluster_se_beta <- coeftest(model, vcov = cluster.vcov(model, multi_cluster))["res_A", 2]
  }
  
  return(results)
}