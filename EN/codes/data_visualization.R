# Visualization of Item DIF Flagging Rates
## Designated as Figures 1–7 in the dissertation.

# Load required packages
library(dplyr)
library(ggplot2)

# Data preparation
## results_data consists of 180 rows containing the results
## obtained from all simulation conditions and serves as
## the dataset used to develop the Machine Learning model.

sample_sizes <- c(250, 500, 1000, 2000, 2500)

data <- results_data %>%
  mutate(
    sample_size = as.numeric(as.character(sample_size)),
    mechanism = factor(
      mechanism,
      levels = c("MCAR", "MAR", "MNAR"),
      labels = c("TSK", "SK", "SOK")
    ),
    
    missing_rate = factor(
      missing_rate,
      levels = c(5, 10, 20),
      labels = c("%5", "%10", "%20")
    ),
    
    Method = factor(
      imputation_method,
      levels = c("multiple_imp", "median_imp", "reg_imp", "zero_imp"),
      labels = c("ÇDA", "OA", "RA", "SA")
    )
  )

str(data)

# Define a common template for the seven figures
flagging_rate_plot <- function(rate, y_axis_title) {
  ggplot(
    data,
    aes(
      x = sample_size,
      y = {{ rate }},
      colour = Method,
      linetype = Method,
      group = Method
    )
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    facet_grid(missing_rate ~ mechanism) +
    scale_x_continuous(
      breaks = sample_sizes
    ) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = 0.03)
    ) +
    scale_colour_manual(
      name = "Imputation Method",
      values = c(
        "ÇDA" = "#F8766D",
        "OA"  = "#7CAE00",
        "RA"  = "#00BFC4",
        "SA"  = "#C77CFF"
      )
    ) +
    scale_linetype_manual(
      name = "Imputation Method",
      values = c(
        "ÇDA" = "solid",
        "OA"  = "solid",
        "RA"  = "solid",
        "SA"  = "dashed"
      )
    ) +
    labs(
      x = "Sample Size",
      y = y_axis_title
    ) +
    theme_bw(base_size = 13, base_family = "AvantGarde") +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
      
      axis.title.x = element_text(face = "bold", margin = margin(t = 10)),
      axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
      axis.text.x = element_text(size = 7.5),
      axis.text.y = element_text(size = 7.5),
      
      strip.background = element_rect(fill = "grey90", colour = "black"),
      strip.text = element_text(face = "bold", size = 11),
      
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 10)
    )
}

# Define y-axis titles
title_dif <- "Item DIF Flagging Rate (%)"
title_c   <- "Item DIF Flagging Rate at C Level (%)"
title_bc  <- "Item DIF Flagging Rate at B or C Level (%)"


# 1. Angoff's DIF Method — TID (Figure 1)
plot_angoff <- flagging_rate_plot(TID, title_dif)

print(plot_angoff)

# 2. Logistic Regression Method — DIF at B or C Level (Figure 2)
plot_lr_bc <- flagging_rate_plot(LR_BC, title_bc)

print(plot_lr_bc)

# 3. Logistic Regression Method — DIF at C Level (Figure 3)
plot_lr_c <- flagging_rate_plot(LR_C, title_c)

print(plot_lr_c)

# 4. Mantel-Haenszel Method — DIF at B or C Level (Figure 4)
plot_mh_bc <- flagging_rate_plot(MH_BC, title_bc)

print(plot_mh_bc)

# 5. Mantel-Haenszel Method — DIF at C Level (Figure 5)
plot_mh_c <- flagging_rate_plot(MH_C, title_c)

print(plot_mh_c)

# 6. Lord's Chi-Square Method — DIF at B or C Level (Figure 6)
plot_lord_bc <- flagging_rate_plot(Lord_BC, title_bc)

print(plot_lord_bc)

# 7. Lord's Chi-Square Method — DIF at C Level (Figure 7)
plot_lord_c <- flagging_rate_plot(Lord_C, title_c)

print(plot_lord_c)


# Visualization of DIF Statistics
## Designated as Figures 8–13 in the dissertation.

# Load required packages
library(dplyr)
library(ggplot2)

# Data preparation
## results_data consists of 180 rows containing the results
## obtained from all simulation conditions and serves as
## the dataset used to develop the Machine Learning model.

sample_sizes <- c(250, 500, 1000, 2000, 2500)

data <- results_data %>%
  mutate(
    sample_size = as.numeric(as.character(sample_size)),
    mechanism = factor(
      mechanism,
      levels = c("MCAR", "MAR", "MNAR"),
      labels = c("TSK", "SK", "SOK")
    ),
    
    missing_rate = factor(
      missing_rate,
      levels = c(5, 10, 20),
      labels = c("%5", "%10", "%20")
    ),
    
    Method = factor(
      imputation_method,
      levels = c("multiple_imp", "median_imp", "reg_imp", "zero_imp"),
      labels = c("ÇDA", "OA", "RA", "SA")
    )
  )


# Define a common template for the six figures
statistics_plot <- function(statistic, y_axis_title) {
  ggplot(
    data,
    aes(
      x = sample_size,
      y = {{ statistic }},
      colour = Method,
      linetype = Method,
      group = Method
    )
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    facet_grid(missing_rate ~ mechanism) +
    scale_x_continuous(
      breaks = sample_sizes
    ) +
    scale_colour_manual(
      name = "Imputation Method",
      values = c(
        "ÇDA" = "#F8766D",
        "OA"  = "#7CAE00",
        "RA"  = "#00BFC4",
        "SA"  = "#C77CFF"
      )
    ) +
    scale_linetype_manual(
      name = "Imputation Method",
      values = c(
        "ÇDA" = "solid",
        "OA"  = "solid",
        "RA"  = "solid",
        "SA"  = "dashed"
      )
    ) +
    labs(
      x = "Sample Size",
      y = y_axis_title
    ) +
    theme_bw(base_size = 13, base_family = "AvantGarde") +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
      
      axis.title.x = element_text(face = "bold", margin = margin(t = 10)),
      axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
      axis.text.x = element_text(size = 7.5),
      axis.text.y = element_text(size = 7.5),
      
      strip.background = element_rect(fill = "grey90", colour = "black"),
      strip.text = element_text(face = "bold", size = 11),
      
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 10)
    )
}


# 8. Angoff's DIF Method — TID_meanDist (Figure 8)
plot_angoff_distance <- statistics_plot(
  TID_meanDist,
  "Mean Angoff Distance Values"
)

print(plot_angoff_distance)

# 9. Logistic Regression Method — LR_meanLogistik (Figure 9)
plot_lr_logistic <- statistics_plot(
  LR_meanLogistik,
  "Mean Logistic Values"
)

print(plot_lr_logistic)

# 10. Logistic Regression Method — LR_meanDeltaR2 (Figure 10)
plot_lr_delta_r2 <- statistics_plot(
  LR_meanDeltaR2,
  "Mean ΔR² Values"
)

print(plot_lr_delta_r2)

# 11. Mantel-Haenszel Method — MH_meanMH (Figure 11)
plot_mh_mean <- statistics_plot(
  MH_meanMH,
  "Mean MH Values"
)

print(plot_mh_mean)

# 12. Lord's Chi-Square Method — Lord_meanLordChi (Figure 12)
plot_lord_chi_square <- statistics_plot(
  Lord_meanLordChi,
  "Mean Chi-Square Values"
)

print(plot_lord_chi_square)

# 13. Lord's Chi-Square Method — Lord_meanDeltaLord (Figure 13)
plot_lord_delta <- statistics_plot(
  Lord_meanDeltaLord,
  "Mean Delta Lord Values"
)

print(plot_lord_delta)