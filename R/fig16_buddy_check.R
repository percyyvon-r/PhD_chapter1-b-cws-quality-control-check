install.packages("Metrics") # if not already installed
# Load necessary libraries
library(readxl)
library(readr)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(Metrics)  

# Read your data (adjust path and sheet as needed)
data <- read_csv("C:/Users/percy/Documents/studies/xlsx/netatmo/tmax_all_csv.csv")

# Ensure 'date' is Date type
data$date <- as.Date(data$date, format = "%d/%m/%Y")

##### Essendon #####
data_essendon <- data %>% filter(near_bom_id == "200")

# Split BOM and PWS
bom_data_essendon <- data_essendon %>% filter(source == "bom")
pws_data_essendon <- data_essendon %>% filter(source == "pws")

# Compute daily mean temperature for all PWS stations
pws_daily_mean <- pws_data_essendon %>%
  group_by(date) %>%
  summarise(PWS_mean = mean(ta, na.rm = TRUE), .groups = "drop")

# Merge with BOM by date
merged_data_essendon <- bom_data_essendon %>%
  select(date, BOM = ta) %>%
  left_join(pws_daily_mean, by = "date") %>%
  filter(!is.na(BOM) & !is.na(PWS_mean))

# Paired t-test
t_test_result <- t.test(merged_data_essendon$BOM, merged_data_essendon$PWS_mean, paired = TRUE)
print(t_test_result)

# Wilcoxon signed-rank test
wilcox_result <- wilcox.test(merged_data_essendon$BOM, merged_data_essendon$PWS_mean, paired = TRUE)
print(wilcox_result)

# Compute RMSE
rmse_value <- rmse(merged_data_essendon$BOM, merged_data_essendon$PWS_mean)

# Count number of unique PWS stations
n_pws <- data_essendon %>% filter(source == "pws") %>% pull(name) %>% unique() %>% length()

# Count number of paired observations used in test
n_data_essendon <- nrow(merged_data_essendon)

#Get the BOM station name
bom_station <- data_essendon %>%
  filter(source == "bom") %>%
  pull(name) %>%
  unique()

# If there’s only one BOM station, use the first value
bom_station <- bom_station[1]

# Scatterplot limits
lims <- range(c(merged_data_essendon$BOM, merged_data_essendon$PWS_mean), na.rm = TRUE)

# Create annotation text
info_text <- paste0(
  "BOM Station: ", bom_station, "\n",
  "RMSE: ", round(rmse_value, 3), " °C\n",
  "Number of PWS: ", n_pws, "\n",
  "Days: ", n_data_essendon
)

# Scatter plot with top-left annotation
p_ea <- ggplot(merged_data_essendon, aes(x = BOM, y = PWS_mean)) +
        geom_point(color = "blue", alpha = 0.8) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        annotate("text",
                 x = min(lims) + 0.1 * diff(lims),  # shift right a bit
                 y = max(lims),                    # top
                 label = info_text,
                 hjust = 0, vjust = 1,             # align left, top
                 size = 4, fontface = "italic") +
        labs(
          title = "BOM vs. Mean PWS (Daily Max Temperature)",
          x = "BOM (°C)",
          y = "Mean PWS (°C)"
        ) +
        coord_fixed() +
        xlim(lims) + 
        ylim(lims) +
        theme_minimal() +
        theme(
          panel.border = element_blank(),
          panel.background = element_rect(fill = "white", color = NA),
          plot.background = element_rect(fill = "white", color = NA),
          panel.spacing = unit(1, "lines")
        )

##### Viewbank 300 #####
data_viewbank <- data %>% filter(near_bom_id == "300")
# Split BOM and PWS
bom_data_viewbank <- data_viewbank %>% filter(source == "bom")
pws_data_viewbank <- data_viewbank %>% filter(source == "pws")

# Compute daily mean temperature for all PWS stations
pws_daily_mean <- pws_data_viewbank %>%
  group_by(date) %>%
  summarise(PWS_mean = mean(ta, na.rm = TRUE), .groups = "drop")

# Merge with BOM by date
merged_data_viewbank <- bom_data_viewbank %>%
  select(date, BOM = ta) %>%
  left_join(pws_daily_mean, by = "date") %>%
  filter(!is.na(BOM) & !is.na(PWS_mean))

# Paired t-test
t_test_result <- t.test(merged_data_viewbank$BOM, merged_data_viewbank$PWS_mean, paired = TRUE)
print(t_test_result)

# Wilcoxon signed-rank test
wilcox_result <- wilcox.test(merged_data_viewbank$BOM, merged_data_viewbank$PWS_mean, paired = TRUE)
print(wilcox_result)

# Compute RMSE
rmse_value <- rmse(merged_data_viewbank$BOM, merged_data_viewbank$PWS_mean)

# Count number of unique PWS stations
n_pws <- data_viewbank %>% filter(source == "pws") %>% pull(name) %>% unique() %>% length()

# Count number of paired observations used in test
n_data_viewbank <- nrow(merged_data_viewbank)

#Get the BOM station name
bom_station <- data_viewbank %>%
  filter(source == "bom") %>%
  pull(name) %>%
  unique()

# If there’s only one BOM station, use the first value
bom_station <- bom_station[1]

# Scatterplot limits
lims <- range(c(merged_data_viewbank$BOM, merged_data_viewbank$PWS_mean), na.rm = TRUE)

# Create annotation text
info_text <- paste0(
  "BOM Station: ", bom_station, "\n",
  "RMSE: ", round(rmse_value, 3), " °C\n",
  "Number of PWS: ", n_pws, "\n",
  "Days: ", n_data_viewbank
)

# Scatter plot with top-left annotation
p_vb <- ggplot(merged_data_viewbank, aes(x = BOM, y = PWS_mean)) +
        geom_point(color = "blue", alpha = 0.8) +
          geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
          annotate("text",
                   x = min(lims) + 0.1 * diff(lims),  # shift right a bit
                   y = max(lims),                    # top
                   label = info_text,
                   hjust = 0, vjust = 1,             # align left, top
                   size = 4, fontface = "italic") +
          labs(
            title = "BOM vs. Mean PWS (Daily Max Temperature)",
            x = "BOM (°C)",
            y = "Mean PWS (°C)"
          ) +
          coord_fixed() +
          xlim(lims) + ylim(lims) +
          theme_minimal() +
          theme(
            panel.border = element_blank(),
            panel.background = element_rect(fill = "white", color = NA),
            plot.background = element_rect(fill = "white", color = NA),
            panel.spacing = unit(1, "lines")
          )

######## Melbourne Airport ###########
data_melbourne_airport <- data %>% filter(near_bom_id == "400")

# Split BOM and PWS
bom_data_melbourne_airport <- data_melbourne_airport %>% filter(source == "bom")
pws_data_melbourne_airport <- data_melbourne_airport %>% filter(source == "pws")

# Compute daily mean temperature for all PWS stations
pws_daily_mean <- pws_data_melbourne_airport %>%
  group_by(date) %>%
  summarise(PWS_mean = mean(ta, na.rm = TRUE), .groups = "drop")

# Merge with BOM by date
merged_data_melbourne_airport <- bom_data_melbourne_airport %>%
  select(date, BOM = ta) %>%
  left_join(pws_daily_mean, by = "date") %>%
  filter(!is.na(BOM) & !is.na(PWS_mean))

# Paired t-test
t_test_result <- t.test(merged_data_melbourne_airport$BOM, merged_data_melbourne_airport$PWS_mean, paired = TRUE)
print(t_test_result)

# Wilcoxon signed-rank test
wilcox_result <- wilcox.test(merged_data_melbourne_airport$BOM, merged_data_melbourne_airport$PWS_mean, paired = TRUE)
print(wilcox_result)

# Compute RMSE
rmse_value <- rmse(merged_data_melbourne_airport$BOM, merged_data_melbourne_airport$PWS_mean)

# Count number of unique PWS stations
n_pws <- data_melbourne_airport %>% filter(source == "pws") %>% pull(name) %>% unique() %>% length()

# Count number of paired observations used in test
n_data_melbourne_airport <- nrow(merged_data_melbourne_airport)

#Get the BOM station name
bom_station <- data_melbourne_airport %>%
  filter(source == "bom") %>%
  pull(name) %>%
  unique()

# If there’s only one BOM station, use the first value
bom_station <- bom_station[1]

# Scatterplot limits
lims <- range(c(merged_data_melbourne_airport$BOM, merged_data_melbourne_airport$PWS_mean), na.rm = TRUE)

# Create annotation text
info_text <- paste0(
  "BOM Station: ", bom_station, "\n",
  "RMSE: ", round(rmse_value, 3), " °C\n",
  "Number of PWS: ", n_pws, "\n",
  "Days: ", n_data_melbourne_airport
)

# Scatter plot with top-left annotation
p_ma <- ggplot(merged_data_melbourne_airport, aes(x = BOM, y = PWS_mean)) +
        geom_point(color = "blue", alpha = 0.8) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        annotate("text",
                 x = min(lims) + 0.1 * diff(lims),  # shift right a bit
                 y = max(lims),                    # top
                 label = info_text,
                 hjust = 0, vjust = 1,             # align left, top
                 size = 4, fontface = "italic") +
        labs(
          title = "BOM vs. Mean PWS (Daily Max Temperature)",
          x = "BOM (°C)",
          y = "Mean PWS (°C)"
        ) +
        coord_fixed() +
        xlim(lims) + ylim(lims) +
        theme_minimal() +
        theme(
          panel.border = element_blank(),
          panel.background = element_rect(fill = "white", color = NA),
          plot.background = element_rect(fill = "white", color = NA),
          panel.spacing = unit(1, "lines")
        )

######## Laverton ###########
data_laverton <- data %>% filter(near_bom_id == "600")

# Split BOM and PWS
bom_data_laverton <- data_laverton %>% filter(source == "bom")
pws_data_laverton <- data_laverton %>% filter(source == "pws")

# Compute daily mean temperature for all PWS stations
pws_daily_mean <- pws_data_laverton %>%
  group_by(date) %>%
  summarise(PWS_mean = mean(ta, na.rm = TRUE), .groups = "drop")

# Merge with BOM by date
merged_data_laverton <- bom_data_laverton %>%
  select(date, BOM = ta) %>%
  left_join(pws_daily_mean, by = "date") %>%
  filter(!is.na(BOM) & !is.na(PWS_mean))

# Paired t-test
t_test_result <- t.test(merged_data_laverton$BOM, merged_data_laverton$PWS_mean, paired = TRUE)
print(t_test_result)

# Wilcoxon signed-rank test
wilcox_result <- wilcox.test(merged_data_laverton$BOM, merged_data_laverton$PWS_mean, paired = TRUE)
print(wilcox_result)

# Compute RMSE
rmse_value <- rmse(merged_data_laverton$BOM, merged_data_laverton$PWS_mean)

# Count number of unique PWS stations
n_pws <- data_laverton %>% filter(source == "pws") %>% pull(name) %>% unique() %>% length()

# Count number of paired observations used in test
n_data_laverton <- nrow(merged_data_laverton)

#Get the BOM station name
bom_station <- data_laverton %>%
  filter(source == "bom") %>%
  pull(name) %>%
  unique()

# If there’s only one BOM station, use the first value
bom_station <- bom_station[1]

# Scatterplot limits
lims <- range(c(merged_data_laverton$BOM, merged_data_laverton$PWS_mean), na.rm = TRUE)

# Create annotation text
info_text <- paste0(
  "BOM Station: ", bom_station, "\n",
  "RMSE: ", round(rmse_value, 3), " °C\n",
  "Number of PWS: ", n_pws, "\n",
  "Days: ", n_data_laverton
)

# Scatter plot with top-left annotation
p_la <- ggplot(merged_data_laverton, aes(x = BOM, y = PWS_mean)) +
        geom_point(color = "blue", alpha = 0.8) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        annotate("text",
                 x = min(lims) + 0.1 * diff(lims),  # shift right a bit
                 y = max(lims),                    # top
                 label = info_text,
                 hjust = 0, vjust = 1,             # align left, top
                 size = 4, fontface = "italic") +
        labs(
          title = "BOM vs. Mean PWS (Daily Max Temperature)",
          x = "BOM (°C)",
          y = "Mean PWS (°C)"
        ) +
        coord_fixed() +
        xlim(lims) + ylim(lims) +
        theme_minimal() +
        theme(
          panel.border = element_blank(),
          panel.background = element_rect(fill = "white", color = NA),
          plot.background = element_rect(fill = "white", color = NA),
          panel.spacing = unit(1, "lines")
        )

ggsave(filename = "essendon_airport_observed_vs_predicted.png", plot = p_ea, width = 12, height = 6, dpi = 300)
ggsave(filename = "melbourne_airport_observed_vs_predicted.png", plot = p_ma, width = 12, height = 6, dpi = 300)
ggsave(filename = "viewbank_observed_vs_predicted.png", plot = p_vb, width = 12, height = 6, dpi = 300)
ggsave(filename = "laverton_observed_vs_predicted.png", plot = p_la, width = 12, height = 6, dpi = 300)