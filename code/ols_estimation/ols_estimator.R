library(sandwich)
library(lmtest)
library(multiwayvcov)


ols_estimator <- function(Y, A, L, main_cluster = NULL, multi_cluster = NULL){
  
  df <- data.frame(Y = Y, A = A, L)
  
  model <- lm(Y ~ A + ., data = df)
  
  model_std <- coeftest(model, vcov = vcovHC(model, type = "HC1"))
  
  beta <- model_std["A", 1]
  
  se_beta <- model_std["A", 2]
  
  results <- list(
    beta = beta,
    se_beta = se_beta
  )
  
  if (!is.null(main_cluster)) {
    
    model_cl <- coeftest(model, vcov = vcovCL(model, cluster = main_cluster))
    
    results$main_cluster_se_beta <- model_cl["A", 2]
  }
  
  if (!is.null(multi_cluster)) {
    
    vcov_multi <- cluster.vcov(model, multi_cluster)
    
    model_multi <- coeftest(model, vcov = vcov_multi)
    
    results$multi_cluster_se_beta <- model_multi["A", 2]
  }
  
  return(results)
}