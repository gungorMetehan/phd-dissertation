# required packages
library(dplyr)
library(ggplot2)

# Angoff's TID Method for DIF Analysis - TID_meanDist
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = TID_meanDist,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average Angoff Distance Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Logistic Regression Method for DIF Analysis - LR_meanLogistik
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = LR_meanLogistik,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average Logistik Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Logistic Regression Method for DIF Analysis - LR_meanDeltaR2
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = LR_meanDeltaR2,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average Delta R^2 Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Mantel-Haenszel Method for DIF Analysis - MH_meanMH
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = MH_meanMH,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average MH Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lord's Chi-Square Method for DIF Analysis - Lord_meanLordChi
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = Lord_meanLordChi,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average Chi-Square Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lord's Chi-Square Method for DIF Analysis - Lord_meanDeltaLord
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("5%", "10%", "20%"))
  ) %>%
  ggplot(
    aes(
      x = sample_size,
      y = Lord_meanDeltaLord,
      color = imputation_method,
      group = imputation_method
    )
  ) +
  geom_line() +
  geom_point() +
  
  facet_grid(
    missing_rate ~ mechanism
  ) +
  
  labs(
    x = "Sample Size",
    y = "Average Delta Lord Values",
    color = "Imputation Method"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )