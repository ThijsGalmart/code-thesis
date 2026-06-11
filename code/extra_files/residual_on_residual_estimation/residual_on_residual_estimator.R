library(SuperLearner)
library(caret)
library(sandwich)
library(lmtest)


# Residual on Residual Estimator

residual_on_residual_estimator <- function(Y, A, L, SL.library, V = 5, cluster_id = NULL){
  
  # Create folds for cross-fitting
  N <- nrow(L)
  folds <- caret::createFolds(1:N, k = V, returnTrain = FALSE)
  
  # Initialize vectors to store cross-fitted predictions
  E_A_given_L <- rep(NA, N)
  E_Y_given_L <- rep(NA, N)
  
  # Cross-fitting loop for E(A|L) and E(Y|L)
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
  }
  
  # Calculate residuals
  res_Y <- Y - E_Y_given_L
  res_A <- A - E_A_given_L
  
  # Select the method
  if(is.null(cluster_id)){
    
    # Fit the OLS and get the results
    model <- lm(res_Y ~ -1 + res_A)
    model_results <- coeftest(model, vcov = sandwich)
    
    # Extract beta
    beta <- model_results[1, 1]
    
    # Extract the standard error
    se_beta <- model_results[1, 2]
    
    # Return results
    list(
      beta = beta,
      se_beta = se_beta
    )
  }else{
    # Fit the OLS and get the results
    model <- lm(res_Y ~ -1 + res_A)
    model_results <- coeftest(model, vcov = sandwich)
    
    # Extract beta
    beta <- model_results[1, 1]
    
    # Extract the standard error
    se_beta <- model_results[1, 2]
    
    # Extract the cluster corrected standard error
    cluster_se_beta <- sqrt(diag(vcovCL(model, cluster = cluster_id)))["res_A"]
    
    # Return results
    list(
      beta = beta,
      se_beta = se_beta,
      cluster_se_beta = cluster_se_beta
    )
  }
}