library(ggplot2)
library(dplyr)
library(stringr)


#### Plotting Function ####


make_forest_plot <- function(names, estimates, standard_errors, title){
  
  lower <- estimates - 1.96 * standard_errors
  upper <- estimates + 1.96 * standard_errors
  
  df <- data.frame(
    Method = names,
    Estimate = estimates,
    Lower = lower,
    Upper = upper
  )
  
  df <- df %>%
    dplyr::mutate(
      Label = paste0(
        Method, "\n",
        sprintf("%.4f [%.4f, %.4f]", Estimate, Lower, Upper)
      ),
      Label = factor(Label, levels = rev(Label))
    )
  
  # Forest plot
  ggplot(df, aes(x = Estimate, y = Label)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray70") +
    geom_errorbarh(aes(xmin = Lower, xmax = Upper),
                   height = 0.15, color = "gray50", linewidth = 1) +
    geom_point(color = "#1E64C8", fill = "#1E64C8",
               shape = 21, size = 4, stroke = 1.2) +
    labs(
      x = "Effect Estimate",
      y = NULL,
      title = title
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      axis.text.y = element_text(size = 11, color = "gray20", lineheight = 0.9),
      axis.text.x = element_text(size = 11, color = "gray30"),
      axis.title.x = element_text(size = 13, color = "gray20", margin = margin(t = 10)),
      plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA)
    )
}


#### Results ####

#### Quality ####


make_forest_plot(
  names = c("OLS Estimator",
            "OLS Estimator (cluster-robust)",
            "Assumption-lean Estimator",
            "Assumption-lean Estimator (cluster-robust)"),
  
  estimates = c(-0.000611773477321135,
                -0.000611773477321135,
                0.000736107797109469,
                0.000736107797109469),
 
  standard_errors = c(0.00109025769215584,
                      0.00127593349092954,
                      0.0025919544367223,
                      0.00283277460582051),
  
  title = "Effect Estimates on Sleep Quality"
)


#### Duration School ####


make_forest_plot(
  names = c("OLS Estimator",
            "OLS Estimator (cluster-robust)",
            "Assumption-lean Estimator",
            "Assumption-lean Estimator (cluster-robust)"),
  
  estimates = c(0.00220428403184874,
                0.00220428403184874,
                0.00582939448973911,
                0.00582939448973911),
  
  standard_errors = c(0.00155272861801317,
                      0.00172473447928466,
                      0.00357185679954676,
                      0.00380979013377019),

  title = "Effect Estimates on Sleep Duration on School Days"
)


#### Duration Weekend ####


make_forest_plot(
  names = c("OLS Estimator",
            "OLS Estimator (cluster-robust)",
            "Assumption-lean Estimator",
            "Assumption-lean Estimator (cluster-robust)"),
  
  estimates = c(0.00210965345841853,
                0.00210965345841853,
                0.00589583097083487,
                0.00589583097083487),
  
  standard_errors = c(0.00194294139516356,
                      0.00210133904992751,
                      0.00474741356350249,
                      0.0049584351345374),
  
  title = "Effect Estimates on Sleep Duration on Weekend Days"
)


#################################################