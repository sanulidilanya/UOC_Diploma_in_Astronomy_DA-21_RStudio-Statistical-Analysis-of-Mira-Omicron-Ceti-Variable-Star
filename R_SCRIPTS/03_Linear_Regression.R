# 03 LINEAR REGRESSION

library(readr)
library(dplyr)
library(ggplot2)

# Read the prepared dataset
input_file <- "Data/mira_visual_data_RStudio_processed_for_modeling.csv"
if (!file.exists(input_file)) {
  stop("Prepared dataset not found. Run 01_1_Data_preparation.R first.")
}

mira_data <- read_csv(input_file, show_col_types = FALSE) %>%
  arrange(jd)

# Read the shared period setting
settings_file <- "Data/mira_model_settings.csv"
if (!file.exists(settings_file)) {
  stop("Model settings not found. Run 01_1_Data_preparation.R first.")
}
model_settings <- read_csv(settings_file, show_col_types = FALSE)
PERIOD_DAYS <- model_settings$period_days[1]
PHASE_REFERENCE_JD <- model_settings$phase_reference_jd[1]

# Create output folders automatically
dir.create("Outputs", showWarnings = FALSE)
dir.create("Images", showWarnings = FALSE)

# Chronological 80:20 training and testing split
split_index <- floor(0.80 * nrow(mira_data))

if (split_index < 10 || split_index >= nrow(mira_data)) {
  stop("Not enough observations to create the training and testing datasets.")
}

train_data <- mira_data[1:split_index, ]
test_data <- mira_data[(split_index + 1):nrow(mira_data), ]

cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")

# Create time and periodic features for regression
make_features <- function(data) {
  phase <- ((data$jd - PHASE_REFERENCE_JD) / PERIOD_DAYS) %% 1
  
  data %>%
    mutate(
      jd_years = (jd - PHASE_REFERENCE_JD) / 365.25,
      phase = phase,
      phase_sin = sin(2 * pi * phase),
      phase_cos = cos(2 * pi * phase),
      phase_sin2 = sin(4 * pi * phase),
      phase_cos2 = cos(4 * pi * phase)
    )
}

train_features <- make_features(train_data)
test_features <- make_features(test_data)

# Model 1: Simple linear regression to examine the long-term time trend
linear_model <- lm(mag ~ jd_years, data = train_features)

# Model 2: Harmonic linear regression to represent periodic brightness changes
# The sine and cosine predictors indicate repeating phase of the variable star.
harmonic_model <- lm(
  mag ~ phase_sin + phase_cos + phase_sin2 + phase_cos2,
  data = train_features
)

# Display model summaries
summary(linear_model)
summary(harmonic_model)

# Generate predictions for the testing dataset
linear_predictions <- predict(linear_model, newdata = test_features)
harmonic_predictions <- predict(harmonic_model, newdata = test_features)
actual_values <- test_features$mag

# Model evaluation function
calculate_metrics <- function(actual, predicted, model_name) {
  tibble(
    Model = model_name,
    MAE = mean(abs(actual - predicted), na.rm = TRUE),
    RMSE = sqrt(mean((actual - predicted)^2, na.rm = TRUE)),
    Test_R_squared = 1 - sum((actual - predicted)^2, na.rm = TRUE) /
      sum((actual - mean(actual, na.rm = TRUE))^2, na.rm = TRUE)
  )
}

regression_metrics <- bind_rows(
  calculate_metrics(actual_values, linear_predictions, "Simple linear trend"),
  calculate_metrics(actual_values, harmonic_predictions, "Harmonic linear regression")
)

print(regression_metrics)
write_csv(regression_metrics, "Outputs/linear_regression_metrics_from_R.csv")

# Save the training and testing split summary
split_summary <- tibble(
  Dataset = c("Training", "Testing"),
  Observations = c(nrow(train_features), nrow(test_features))
)

write_csv(split_summary, "Outputs/linear_regression_train_test_summary_from_R.csv")

# Save actual and predicted magnitude values
prediction_results <- tibble(
  Julian_Date = test_features$jd,
  Observation_Date = test_features$observation_date,
  Actual_Magnitude = actual_values,
  Linear_Trend_Prediction = as.numeric(linear_predictions),
  Harmonic_Regression_Prediction = as.numeric(harmonic_predictions),
  Harmonic_Regression_Residual = actual_values - as.numeric(harmonic_predictions)
)

write_csv(prediction_results, "Outputs/linear_regression_predictions_from_R.csv")

# Save model coefficients
linear_coefficients <- as.data.frame(coef(summary(linear_model)))
linear_coefficients$Term <- rownames(linear_coefficients)
rownames(linear_coefficients) <- NULL
write_csv(as_tibble(linear_coefficients), "Outputs/linear_regression_coefficients_from_R.csv")

harmonic_coefficients <- as.data.frame(coef(summary(harmonic_model)))
harmonic_coefficients$Term <- rownames(harmonic_coefficients)
rownames(harmonic_coefficients) <- NULL
write_csv(as_tibble(harmonic_coefficients), "Outputs/harmonic_regression_coefficients_from_R.csv")

# export
writeLines(capture.output(summary(linear_model)), "Outputs/linear_regression_model_summary_from_R.txt")
writeLines(capture.output(summary(harmonic_model)), "Outputs/harmonic_regression_model_summary_from_R.txt")

# Actual versus predicted values for the harmonic regression model
plot1 <- ggplot(prediction_results, aes(x = Julian_Date)) +
  geom_point(aes(y = Actual_Magnitude), alpha = 0.45, colour = "black", size = 0.9) +
  geom_line(aes(y = Harmonic_Regression_Prediction), colour = "red", linewidth = 0.8) +
  scale_y_reverse() +
  labs(
    title = "Actual and Predicted Mira Magnitudes",
    subtitle = paste("Harmonic regression; working period:", PERIOD_DAYS, "days"),
    x = "Julian Date",
    y = "Visual magnitude (lower = brighter)"
  ) +
  theme_minimal()

ggsave("Images/Linear_Regression_actual_vs_predicted.png", plot1, width = 10, height = 6, dpi = 220)

# Residual plot for harmonic regression
plot2 <- ggplot(prediction_results, aes(x = Harmonic_Regression_Prediction, y = Harmonic_Regression_Residual)) +
  geom_point(alpha = 0.45, colour = "purple", size = 0.9) +
  geom_hline(yintercept = 0, colour = "red", linetype = "dashed") +
  labs(
    title = "Harmonic Regression Residual Plot",
    x = "Predicted magnitude",
    y = "Residual (actual - predicted)"
  ) +
  theme_minimal()

ggsave("Images/Harmonic_regression_residuals.png", plot2, width = 8, height = 5, dpi = 220)

# Normal Q-Q plot for harmonic regression residuals
png("Images/Harmonic_regression_qqplot.png", width = 1000, height = 750, res = 120)
qqnorm(residuals(harmonic_model), main = "Harmonic Regression Normal Q-Q Plot")
qqline(residuals(harmonic_model), col = "red", lwd = 2)
dev.off()

cat("Check the Outputs and Images folders.\n")
