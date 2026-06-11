plot_policy_estimates <- function(
    policies,
    estimates,
    lower,
    upper,
    old_mean,
    title = "Population Intervention Estimates",
    xlabel = "Counterfactual Mean (95% CI)"
) {
  library(ggplot2)
  library(dplyr)
  
  df <- tibble(
    policy = policies,
    estimate = estimates,
    lower = lower,
    upper = upper,
    old_mean = old_mean
  ) %>%
    mutate(
      policy_label = paste0(
        policy, "\n",
        round(estimate, 3),
        "  [", round(lower, 3), " , ", round(upper, 3), "]"
      ),
      policy_label = factor(policy_label, levels = policy_label)
    )
  
  ggplot(df, aes(x = estimate, y = policy_label)) +
    
    geom_errorbarh(
      aes(xmin = lower, xmax = upper),
      height = 0.2,
      size = 1
    ) +
    
    geom_point(size = 4) +
    
    geom_vline(
      xintercept = old_mean[1],
      linetype = "dashed",
      color = "#1E64C8",
      linewidth = 1
    ) +
    
    labs(
      title = title,
      x = xlabel,
      y = ""
    ) +
    
    theme_minimal(base_size = 14) +
    theme(
      axis.text.y = element_text(size = 11),
      plot.title = element_text(size = 16, face = "bold"),
      plot.margin = margin(10, 20, 10, 20)
    )
}





##### LMTP VS TXSHIFT #####


#### QUALITY ####

policies <- c("txshift 30", "lmtp 30", "txshift 10", "lmtp 10", "txshift 1", "lmtp 1")
estimates <- c(2.7467, 2.87, 2.8779, 2.898, 2.9116, 2.938)
lower <- c(2.7375, 2.866, 2.8674, 2.893, 2.8976, 2.926)
upper <- c(2.756, 2.874, 2.8883, 2.903, 2.9257, 2.95)
old_mean <- 2.91043

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Quality",
  xlabel = "Estimated counterfactual mean sleep quality"
)

#### DURATION SCHOOL ####

policies <- c("txshift 30", "lmtp 30", "txshift 10", "lmtp 10", "txshift 1", "lmtp 1")
estimates <- c(7.4157, 7.336, 7.3771, 7.308, 7.3017, 7.357)
lower <- c(7.4044, 7.328, 7.361, 7.3, 7.2815, 7.34)
upper <- c(7.427, 7.344, 7.3933, 7.316, 7.3219, 7.373)
old_mean <- 7.299875

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Duration (School)",
  xlabel = "Estimated counterfactual mean sleep duration"
)

#### DURATION WEEKEND ####

policies <- c("txshift 30", "lmtp 30", "txshift 10", "lmtp 10", "txshift 1", "lmtp 1")
estimates <- c(9.5121, 9.057, 9.3342, 9.033, 9.0361, 9.081)
lower <- c(9.4888, 9.051, 9.3096, 9.025, 9.0111, 9.056)
upper <- c(9.5353, 9.063, 9.3588, 9.041, 9.0611, 9.106)
old_mean <- 9.024599

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Duration (Weekend)",
  xlabel = "Estimated counterfactual mean sleep duration"
)


###

##### LMTP VS AL #####


#### QUALITY ####

policies <- c("Adding 1 AL-estimate to the average", "Adding 1 to the school start time using lmtp")
estimates <- c(2.91043 + 0.000676622717188196, 2.945)
lower <- c(2.91043 + 0.000676622717188196 - 1.96 * 0.00284348601419014, 2.926)
upper <- c(2.91043 + 0.000676622717188196 + 1.96 * 0.00284348601419014, 2.965)
old_mean <- 2.91043

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Comparison between the AL-estimator and lmtp for Sleep Quality",
  xlabel = "Estimated counterfactual mean sleep quality"
)

#### DURATION SCHOOL ####

policies <- c("Adding 1 AL-estimate to the average", "Adding 1 to the school start time using lmtp")
estimates <- c(7.299875 + 0.00604218622496308, 7.378)
lower <- c(7.299875 + 0.00604218622496308 + 1.96 * 0.00379225995623999, 7.35)
upper <- c(7.299875 + 0.00604218622496308 - 1.96 * 0.00379225995623999, 7.406)
old_mean <- 7.299875

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Comparison between the AL-estimator and lmtp for Sleep Duration (School)",
  xlabel = "Estimated counterfactual mean sleep duration"
)

#### DURATION WEEKEND ####

policies <- c("Adding 1 AL-estimate to the average", "Adding 1 to the school start time using lmtp")
estimates <- c(9.024599 + 0.00588915919746461, 9.095)
lower <- c(9.024599 + 0.00588915919746461 + 1.96 * 0.00488403660908626, 9.055)
upper <- c(9.024599 + 0.00588915919746461 - 1.96 * 0.00488403660908626, 9.135)
old_mean <- 9.024599

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Comparison between the AL-estimator and lmtp for Sleep Duration (Weekend)",
  xlabel = "Estimated counterfactual mean sleep duration"
)


###

##### MODIFIED TREATMENT POLICIES #####


#### QUALITY ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(2.887, 2.898, 2.905, 2.918)
lower <- c(2.878, 2.887, 2.893, 2.9)
upper <- c(2.896, 2.908, 2.916, 2.936)
old_mean <- 2.91043

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Quality",
  xlabel = "Estimated counterfactual mean sleep quality"
)

#### DURATION SCHOOL ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(7.343, 7.308, 7.31, 7.304)
lower <- c(7.321, 7.286, 7.286, 7.272)
upper <- c(7.364, 7.33, 7.334, 7.336)
old_mean <- 7.299875

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Duration (School)",
  xlabel = "Estimated counterfactual mean sleep duration"
)

#### DURATION WEEKEND ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(9.057, 9.037, 9.038, 9.052)
lower <- c(9.04, 9.018, 9.017, 9.018)
upper <- c(9.074, 9.056, 9.059, 9.086)
old_mean <- 9.024599

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Estimates for Sleep Duration (Weekend)",
  xlabel = "Estimated counterfactual mean sleep duration"
)


###

##### MODIFIED TREATMENT POLICIES NEW #####


#### QUALITY ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(-0.038, -0.01, -0.005, 0.004)
lower <- c(-0.057, -0.028, -0.021, -0.013)
upper <- c(-0.02, 0.008, 0.01, 0.02)
old_mean <- 0

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Effect Estimates for Sleep Quality",
  xlabel = "Estimated intervention effect on sleep quality"
)

#### DURATION SCHOOL ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(0.016, 0.005, 0.003, 0.0)
lower <- c(-0.014, -0.023, -0.022, -0.027)
upper <- c(0.045, 0.033, 0.028, 0.027)
old_mean <- 0

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Effect Estimates for Sleep Duration (School)",
  xlabel = "Estimated intervention effect on sleep duration"
)

#### DURATION WEEKEND ####

policies <- c("Adding 30 min if in range", "Adding 10 min if in range", "Adding 5 min if in range", "Earlier than 8:30 to 8:30")
estimates <- c(0.032, 0.015, 0.008, 0.018)
lower <- c(-0.003, -0.019, -0.022, -0.015)
upper <- c(0.068, 0.049, 0.038, 0.05)
old_mean <- 0

plot_policy_estimates(
  policies = policies,
  estimates = estimates,
  lower = lower,
  upper = upper,
  old_mean = old_mean,
  title = "Intervention Effect Estimates for Sleep Duration (Weekend)",
  xlabel = "Estimated intervention effect on sleep duration"
)



#################################################