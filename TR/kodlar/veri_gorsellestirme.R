# gerekli paketler
library(dplyr)
library(ggplot2)

# Angoff's DMG Yontemiyle DMF Analizi - TID_meanDist
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama Angoff Uzaklik Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lojistik Regresyon Yöntemiyle DMF Analizi - LR_meanLogistik
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama Logistik Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lojistik Regresyon Yöntemiyle DMF Analizi - LR_meanDeltaR2
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama Delta R^2 Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Mantel-Haenszel Yöntemiyle DMF Analizi - MH_meanMH
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama MH Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lordu'un Ki-Karesi Yöntemiyle DMF Analizi - Lord_meanLordChi
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama Ki-Kare Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Lordu'un Ki-Karesi Yöntemiyle DMF Analizi - Lord_meanDeltaLord
results_data %>%
  mutate(
    sample_size = factor(sample_size),
    mechanism = factor(mechanism,
                       levels = c("MCAR", "MAR", "MNAR"),
                       labels = c("TSK", "SK", "SOK")),
    missing_rate = factor(missing_rate,
                          levels = c(5, 10, 20),
                          labels = c("%5", "%10", "%20")),
    
    imputation_method = recode(
      imputation_method,
      "median_imp"   = "OA",
      "multiple_imp"  = "CDA",
      "reg_imp"       = "RA",
      "zero_imp"      = "SA"
    )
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
    x = "Orneklem Buyuklugu",
    y = "Ortalama Delta Lord Degerleri",
    color = "Atama Yontemi"
  ) +
  theme_bw(base_family = "AvantGarde") +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )