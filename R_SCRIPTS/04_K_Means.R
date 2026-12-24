# 4  K-MEANS CLUSTERING


library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(cluster)

# Read -> prepared dataset
input_file <- "Data/Mira_visual_data_RStudio_processed_for_modeling.csv"
if (!file.exists(input_file)) {
  stop("Prepared dataset not found. Run 01_Data_preparation.R first.")
}

mira_data <- read_csv(input_file, show_col_types = FALSE) %>%
  arrange(jd)

# Read -> shared period setting
settings_file <- "Data/mira_model_settings.csv"
if (!file.exists(settings_file)) {
  stop("Model settings not found. Run 01_Data_preparation.R first.")
}
model_settings <- read_csv(settings_file, show_col_types = FALSE)
PERIOD_DAYS <- model_settings$period_days[1]
PHASE_REFERENCE_JD <- model_settings$phase_reference_jd[1]


# Calculate phase and create circular phase features
phase <- ((mira_data$jd - PHASE_REFERENCE_JD) / PERIOD_DAYS) %% 1

cluster_data <- data.frame(
  mag = mira_data$mag,
  phase_sin = sin(2 * pi * phase),
  phase_cos = cos(2 * pi * phase)
)

# Standardise the clustering variables
scaled_features <- scale(cluster_data)

# scaled data
summary(scaled_features)

# Use a reproducible sample to assess possible cluster counts
set.seed(42)
sample_size <- min(2500, nrow(scaled_features))
sample_rows <- sort(sample(seq_len(nrow(scaled_features)), sample_size))
sample_scaled <- scaled_features[sample_rows, , drop = FALSE]

# Test K values from 2 to 8 using WSS and average silhouette width
k_values <- 2:8
k_diagnostics <- data.frame(
  k = k_values,
  sample_withinss = NA_real_,
  mean_sample_silhouette = NA_real_
)

set.seed(42)
sample_distances <- dist(sample_scaled)

for (i in seq_along(k_values)) {
  k <- k_values[i]
  
  sample_kmeans <- kmeans(
    sample_scaled,
    centers = k,
    nstart = 25,
    iter.max = 300
  )
  
  sample_silhouette <- cluster::silhouette(
    sample_kmeans$cluster,
    sample_distances
  )
  
  k_diagnostics$sample_withinss[i] <- sample_kmeans$tot.withinss
  k_diagnostics$mean_sample_silhouette[i] <- mean(sample_silhouette[, "sil_width"])
}

print(k_diagnostics)
write_csv(k_diagnostics, "Outputs/k_means_k_diagnostics_from_R.csv")

# Select the K value with the highest average sample silhouette
best_k <- k_diagnostics$k[which.max(k_diagnostics$mean_sample_silhouette)]
cat("Selected number of clusters:", best_k, "\n")

# Fit the final K-means model using all prepared observations
set.seed(42)
kmeans_model <- kmeans(
  scaled_features,
  centers = best_k,
  nstart = 50,
  iter.max = 300
)

mira_data$phase <- phase
mira_data$cluster <- factor(kmeans_model$cluster)

# Save observation-level cluster assignments
cluster_assignments <- mira_data %>%
  select(jd, observation_date, mag, phase, observer, cluster)

write_csv(cluster_assignments, "Outputs/k_means_observation_cluster_assignments_from_R.csv")

# Generate cluster profiles using the original measurement units
cluster_profile <- mira_data %>%
  group_by(cluster) %>%
  summarise(
    observations = n(),
    mean_magnitude = mean(mag, na.rm = TRUE),
    median_magnitude = median(mag, na.rm = TRUE),
    standard_deviation_magnitude = sd(mag, na.rm = TRUE),
    mean_phase_sin = mean(sin(2 * pi * phase), na.rm = TRUE),
    mean_phase_cos = mean(cos(2 * pi * phase), na.rm = TRUE),
    circular_mean_phase = (atan2(mean_phase_sin, mean_phase_cos) / (2 * pi)) %% 1,
    .groups = "drop"
  )

print(cluster_profile)
write_csv(cluster_profile, "Outputs/kmeans_cluster_profile_from_R.csv")

# Convert the scaled cluster centres back to the original feature units
centres_original <- as.data.frame(
  sweep(
    sweep(as.matrix(kmeans_model$centers), 2, attr(scaled_features, "scaled:scale"), `*`),
    2,
    attr(scaled_features, "scaled:center"),
    `+`
  )
)

centres_original$cluster <- factor(seq_len(nrow(centres_original)))
centres_original <- centres_original %>%
  select(cluster, mag, phase_sin, phase_cos)

write_csv(centres_original, "Outputs/kmeans_cluster_centres_from_R.csv")

# Calculate silhouette quality for a reproducible sample using the selected K
set.seed(42)
final_sample_model <- kmeans(
  sample_scaled,
  centers = best_k,
  nstart = 25,
  iter.max = 300
)

final_silhouette <- cluster::silhouette(
  final_sample_model$cluster,
  sample_distances
)

kmeans_summary <- tibble(
  selected_clusters = best_k,
  sample_size_for_silhouette = sample_size,
  mean_sample_silhouette = mean(final_silhouette[, "sil_width"]),
  random_seed = 42,
  nstart = 50,
  features_used = "mag, phase_sin, phase_cos",
  period_days = PERIOD_DAYS
)

write_csv(kmeans_summary, "Outputs/k_means_model_summary_from_R.csv")

# Elbow assessment graph
plot1 <- ggplot(k_diagnostics, aes(x = k, y = sample_withinss)) +
  geom_line(colour = "red") +
  geom_point(colour = "blue", size = 2) +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "K-means Elbow Assessment",
    subtitle = "Based on a reproducible sample of observations",
    x = "Number of clusters (K)",
    y = "Within-cluster sum of squares"
  ) +
  theme_minimal()

ggsave("Images/k_means_elbow_from_R.png", plot1, width = 8, height = 5, dpi = 220)

# Average silhouette by K
plot2 <- ggplot(k_diagnostics, aes(x = k, y = mean_sample_silhouette)) +
  geom_line(colour = "darkgreen") +
  geom_point(colour = "orange", size = 2) +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "K-means Average Silhouette by K",
    x = "Number of clusters (K)",
    y = "Mean silhouette width"
  ) +
  theme_minimal()

ggsave("Images/k_means_silhouette_by_k_from_R.png", plot2, width = 8, height = 5, dpi = 220)

# Visualise clusters using phase and magnitude
plot3 <- ggplot(mira_data, aes(x = phase, y = mag, colour = cluster)) +
  geom_point(alpha = 0.5, size = 0.9) +
  scale_y_reverse() +
  labs(
    title = paste("Mira Observations Grouped by K-means (K =", best_k, ")"),
    x = "Phase",
    y = "Visual magnitude (lower = brighter)",
    colour = "Cluster"
  ) +
  theme_minimal()

ggsave("Images/k_means_clusters_phase_magnitude.png", plot3, width = 9, height = 6, dpi = 220)

# Compare mean magnitude across clusters
plot4 <- ggplot(cluster_profile, aes(x = cluster, y = mean_magnitude, fill = cluster)) +
  geom_col() +
  labs(
    title = "Mean Visual Magnitude by K-means Cluster",
    x = "Cluster",
    y = "Mean visual magnitude (lower = brighter)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("Images/k_means_cluster_mean_magnitude.png", plot4, width = 8, height = 5, dpi = 220)

