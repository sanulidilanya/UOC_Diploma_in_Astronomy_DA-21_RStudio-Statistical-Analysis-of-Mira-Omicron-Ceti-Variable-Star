# 02 EXPLORATORY DATA ANALYSIS (EDA)

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

# Read the prepared dataset
input_file <- "Data/Mira_visual_data_RStudio_processed_for_modeling.csv"

if (!file.exists(input_file)) {
  stop("Prepared dataset not found. Run 01_1_Data_preparation.R first.")
}

mira_data <- read_csv(input_file, show_col_types = FALSE)

# Read the shared period setting
settings_file <- "Data/mira_model_settings.csv"
if (!file.exists(settings_file)) {
  stop("Model settings not found. Run 01_1_Data_preparation.R first.")
}
model_settings <- read_csv(settings_file, show_col_types = FALSE)
PERIOD_DAYS <- model_settings$period_days[1]
PHASE_REFERENCE_JD <- model_settings$phase_reference_jd[1]

# Dataset structure and summary
head(mira_data)
dim(mira_data)
str(mira_data)
summary(mira_data)

# Descriptive statistics for Visual magnitude and observation time
eda_summary <- mira_data %>%
  summarise(
    total_observations = n(),
    mean_magnitude = mean(mag, na.rm = TRUE),
    median_magnitude = median(mag, na.rm = TRUE),
    standard_deviation = sd(mag, na.rm = TRUE),
    minimum_magnitude = min(mag, na.rm = TRUE),
    first_quartile = quantile(mag, 0.25, na.rm = TRUE),
    third_quartile = quantile(mag, 0.75, na.rm = TRUE),
    maximum_magnitude = max(mag, na.rm = TRUE),
    first_julian_date = min(jd, na.rm = TRUE),
    last_julian_date = max(jd, na.rm = TRUE),
    observer_count = n_distinct(observer)
  )

write_csv(eda_summary, "Outputs/EDA_descriptive_statistics_from_R.csv")

# Annual observation counts and magnitude summaries
annual_summary <- mira_data %>%
  group_by(year) %>%
  summarise(
    observation_count = n(),
    mean_magnitude = mean(mag, na.rm = TRUE),
    median_magnitude = median(mag, na.rm = TRUE),
    standard_deviation = sd(mag, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year)

write_csv(annual_summary, "Outputs/EDA_annual_summary_from_R.csv")

# Observer frequency table
observer_frequency <- mira_data %>%
  count(observer, name = "observation_count", sort = TRUE)

write_csv(observer_frequency, "Outputs/EDA_observer_frequency_from_R.csv")

# Calculate phase using the period supplied in the shared settings file
mira_data <- mira_data %>%
  mutate(
    phase = ((jd - PHASE_REFERENCE_JD) / PERIOD_DAYS) %% 1
  )

# 1. Visual light curve over observation date
plot1 <- ggplot(mira_data, aes(x = observation_date, y = mag)) +
  geom_point(alpha = 0.35, size = 0.8, colour = "navyblue") +
  scale_y_reverse() +
  labs(
    title = "Mira Visual-band Light Curve",
    x = "Observation date",
    y = "Visual magnitude (lower = brighter)"
  ) +
  theme_minimal()

ggsave("Images/01_mira_visual_light_curve.png", plot1, width = 10, height = 6, dpi = 220)

# 2. Distribution of Visual magnitudes
plot2 <- ggplot(mira_data, aes(x = mag)) +
  geom_histogram(bins = 40, fill = "steelblue", colour = "white") +
  labs(
    title = "Distribution of Mira Visual Magnitudes",
    x = "Visual magnitude",
    y = "Number of observations"
  ) +
  theme_minimal()

ggsave("Images/02_magnitude_distribution.png", plot2, width = 8, height = 6, dpi = 220)

# 3. Magnitude against Julian Date
plot3 <- ggplot(mira_data, aes(x = jd, y = mag)) +
  geom_point(alpha = 0.35, size = 0.8, colour = "darkgreen") +
  scale_y_reverse() +
  labs(
    title = "Mira Magnitude Against Julian Date",
    x = "Julian Date",
    y = "Visual magnitude (lower = brighter)"
  ) +
  theme_minimal()

ggsave("Images/03_magnitude_vs_julian_date.png", plot3, width = 10, height = 6, dpi = 220)

# 4. Annual observation counts
plot4 <- ggplot(annual_summary, aes(x = year, y = observation_count)) +
  geom_col(fill = "darkorange") +
  scale_x_continuous(breaks = sort(unique(annual_summary$year))) +
  labs(
    title = "Annual Distribution of Mira Observations",
    x = "Year",
    y = "Number of observations"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("Images/04_annual_observation_counts.png", plot4, width = 9.5, height = 6, dpi = 220)

# 5. Magnitude distribution by year
plot5 <- ggplot(mira_data, aes(x = factor(year), y = mag)) +
  geom_boxplot(fill = "mediumpurple", outlier.alpha = 0.25) +
  scale_y_reverse() +
  labs(
    title = "Mira Magnitude Distribution by Year",
    x = "Year",
    y = "Visual magnitude (lower = brighter)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("Images/05_magnitude_by_year.png", plot5, width = 10, height = 6, dpi = 220)

# 6. Phase-folded light curve
plot6 <- ggplot(mira_data, aes(x = phase, y = mag)) +
  geom_point(alpha = 0.35, size = 0.8, colour = "firebrick") +
  scale_y_reverse() +
  labs(
    title = "Mira Phase-folded Visual Light Curve",
    subtitle = paste("Working period:", PERIOD_DAYS, "days"),
    x = "Phase",
    y = "Visual magnitude (lower = brighter)"
  ) +
  theme_minimal()

ggsave("Images/06_phase_folded_light_curve.png", plot6, width = 9, height = 6, dpi = 220)

