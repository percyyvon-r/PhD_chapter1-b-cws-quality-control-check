#install.packages("ggrepel")
# Load required packages
library(readr)
library(ggplot2)
library(ggrepel)
library(dplyr)

# Load the data (ta_pre_vs_ta_obs)
data <- read.csv("C:/Users/percy/Documents/studies/new_approach_uhi/crowdQC_to_EBK/910_pwrs_pred_vsObs.csv")

# View column names
names(data)

# Assuming columns are named "ta_obs" and "ta_pre"
ta_obs <- data$ta_obs
ta_pre <- data$ta_pre

# Paired t-test
t_test_result <- t.test(ta_obs, ta_pre, paired = TRUE)
print(t_test_result)

####
# Wilcoxon signed-rank test
wilcox_result <- wilcox.test(ta_obs, ta_pre, paired = TRUE)
print(wilcox_result)



# Compute R² and RMSE
r2 <- cor(data$ta_obs, data$ta_pre, use = "complete.obs")^2
rmse <- sqrt(mean((data$ta_obs - data$ta_pre)^2, na.rm = TRUE))

# Optional: add a variable like station name if needed
# For example: bom_station <- "Station XYZ"
# If you don't want it, just remove that line from info_text
# bom_station <- "Station XYZ"

# Create info text
info_text <- paste0(
  "RMSE: ", round(rmse, 3), " °C\n",
  "R²: ", round(r2, 3)
)

# Set limits
lims <- range(c(data$ta_obs, data$ta_pre), na.rm = TRUE)
min_val <- min(lims)
max_val <- max(lims)

p <- ggplot(data, aes(x = ta_obs, y = ta_pre, color = station)) +   # color by station
  geom_point(alpha = 0.5, size = 3) +                          # points colored by station
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  annotate("text",
           x = min_val + 0.05 * (max_val - min_val),
           y = max_val - 0.17 * (max_val - min_val),
           label = info_text, fontface = "italic",
           hjust = 0, size = 4, color = "red") +
  labs(title = "Observed vs. Predicted",
       x = "Observed (°C)",
       y = "Predicted (°C)",
       color = "Station") +               # legend title
  coord_fixed() +
  xlim(min_val, max_val) +
  ylim(min_val, max_val) +
  theme_minimal() + 
  theme(
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    panel.border = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.spacing = unit(1, "lines"),
    legend.position = "right"
  )

ggsave(filename = "oct_observed_vs_predicted.png", plot = p, width = 12, height = 6, dpi = 300)