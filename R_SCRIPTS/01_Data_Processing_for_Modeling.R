# 1 DATA PREPARATION - MIRA VARIABLE STAR (OMI CET)

library(tidyverse)
library(vroom)
# Import the original AAVSO observations dataset
input_file <- "../Data/observations_20261018_095412.csv"

if (!file.exists(input_file)) {
  stop("Original dataset not found. Check the folder path again.")
}

mira_data <- read_csv(input_file, show_col_types = FALSE)

# Create the required folders automatically
dir.create("Data", showWarnings = FALSE)
dir.create("Outputs", showWarnings = FALSE)
dir.create("Images", showWarnings = FALSE)

# Data inspection
head(mira_data)
tail(mira_data)
dim(mira_data)
colnames(mira_data)
str(mira_data)
summary(mira_data)

# Check that the required columns are available
required_columns <- c("jd", "mag", "fainterthan", "band", "observer")
missing_columns <- setdiff(required_columns, colnames(mira_data))

if (length(missing_columns) > 0) {
  stop(paste("Required columns are missing:", paste(missing_columns, collapse = ", ")))
}

# Missing values in the original dataset
missing_values <- colSums(is.na(mira_data))
print(missing_values)

total_missing <- sum(is.na(mira_data))
print(total_missing)

missing_summary <- tibble(
  Variable = names(missing_values),
  Missing_Count = as.integer(missing_values)
)

write_csv(missing_summary, "Outputs/missing_data_values_from_R.csv")

# Photometric band frequency table
band_frequency <- mira_data %>%
  count(band, name = "observation_count", sort = TRUE)

print(band_frequency)
write_csv(band_frequency, "Outputs/R_Studio_photometric_band_frequency.csv")

# Select Visual-band observations for the main analysis
visual_data <- mira_data %>%
  filter(band == "Visual") %>%
  mutate(
    observation_datetime = as.POSIXct(
      (jd - 2440587.5) * 86400,
      origin = "1970-01-01",
      tz = "UTC"
    ),
    observation_date = as.Date(observation_datetime),
    year = as.integer(format(observation_date, "%Y"))
  ) %>%
  arrange(jd)

# Separate fainter-than observations from direct magnitude measurements
visual_fainter_than <- visual_data %>%
  filter(fainterthan == TRUE)

visual_modeling_data <- visual_data %>%
  filter(
    fainterthan == FALSE,
    is.finite(jd),
    is.finite(mag)
  ) %>%
  arrange(jd)

# Check the prepared modelling dataset
print(dim(visual_modeling_data))
print(colnames(visual_modeling_data))
str(visual_modeling_data)
summary(visual_modeling_data)

# Check repeated observations and exact duplicate rows
repeated_jd <- sum(duplicated(visual_modeling_data$jd))
exact_duplicates <- sum(duplicated(visual_modeling_data))

quality_checks <- tibble(
  Check = c(
    "Original observations",
    "Original variables",
    "Visual-band observations",
    "Visual fainter-than observations",
    "Final Visual modelling observations",
    "Missing Julian Dates in modelling data",
    "Missing magnitudes in modelling data",
    "Repeated Julian Date values",
    "Exact duplicate rows"
  ),
  Result = c(
    nrow(mira_data),
    ncol(mira_data),
    nrow(visual_data),
    nrow(visual_fainter_than),
    nrow(visual_modeling_data),
    sum(is.na(visual_modeling_data$jd)),
    sum(is.na(visual_modeling_data$mag)),
    repeated_jd,
    exact_duplicates
  )
)

print(quality_checks)
write_csv(quality_checks, "Outputs/R_Studio_data_quality_checks.csv")

# Save the prepared dataset for the remaining R scripts
output_file <- "Data/Mira_visual_data_RStudio_processed_for_modeling.csv"

write_csv(
  visual_modeling_data,
  output_file
)

# Save the fainter-than observations separately for reference
write_csv(
  visual_fainter_than,
  "Outputs/R_Studio_visual_fainter_than_observations.csv"
)

# Save summary of the prepared dataset
preparation_summary <- visual_modeling_data %>%
  summarise(
    observations = n(),
    first_observation_date = min(observation_date),
    last_observation_date = max(observation_date),
    first_julian_date = min(jd),
    last_julian_date = max(jd),
    minimum_magnitude = min(mag),
    maximum_magnitude = max(mag),
    mean_magnitude = mean(mag),
    median_magnitude = median(mag),
    standard_deviation = sd(mag),
    number_of_observers = n_distinct(observer)
  )

write_csv(preparation_summary, "Outputs/R_Studio_preprocessing_summary.csv")

# Save the period to used by the regression and K-means scripts
PERIOD_DAYS <- 333.26
PHASE_REFERENCE_JD <- min(visual_modeling_data$jd)

model_settings <- tibble(
  period_days = PERIOD_DAYS,
  phase_reference_jd = PHASE_REFERENCE_JD,
  period_status = "Provisional - confirm against the final periodogram result"
)

write_csv(model_settings, "Data/mira_model_settings.csv")

# verify the saved file
updated_dataset <- read_csv(output_file, show_col_types = FALSE)

print(dim(updated_dataset))
print(colnames(updated_dataset))

cat("Check the Data, Outputs and Images folders.\n")
