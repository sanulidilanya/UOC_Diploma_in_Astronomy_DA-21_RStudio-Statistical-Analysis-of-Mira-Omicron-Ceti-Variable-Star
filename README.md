# UOC_Diploma_in_Astronomy_DA-21_RStudio-Statistical-Analysis-of-Mira-Omicron-Ceti-Variable-Star
Period Determination and RStudio Statistical Analysis of Mira (Omicron Ceti) Variable Star

This repository contains the RStudio statistical analysis component of DA-21, Diploma in Astronomy mini project, Period Determination and RStudio Statistical Analysis of Mira (Omicron Ceti) Variable Star. Using observational light-curve data obtained from the American Association of Variable Star Observers (AAVSO) database, this analysis focuses on exploring, cleaning, and statistically examining the brightness variations of Mira (Omicron Ceti), a well-known long-period variable star. While the broader project investigates its pulsation period determination, this repository is dedicated strictly to the R scripts, statistical computations, and visual outputs generated in RStudio to support those astronomical findings.

## Repository Structure

This repository is organized into four main folders covering the complete RStudio statistical analysis workflow:

### 1. `R_SCRIPTS/`
Contains the ordered R scripts used to run the entire analysis pipeline in RStudio:
* **`01_Data_Processing_for_Modeling.R`** – Cleans, validates, and prepares the raw AAVSO observational dataset for statistical modeling.
* **`02_EDA.R`** – Performs Exploratory Data Analysis (EDA), including descriptive statistics, annual trends, and light-curve visualizations.
* **`03_Linear_Regression.R`** – Fits and evaluates linear and harmonic regression models on the Mira (Omicron Ceti) light-curve data.
* **`04_K_Means.R`** – Applies K-Means clustering to phase and magnitude data, including elbow and silhouette diagnostics.

### 2. `processed_dataset_for_modelling/`
Stores the cleaned datasets and configuration files ready for modeling:
* **`Mira_visual_data_RStudio_processed_for_modeling.csv`** – The cleaned, processed visual magnitude dataset generated in RStudio.
* **`mira_model_settings.csv`** – Parameter settings used for the statistical models.

### 3. `Spreadsheet Results/`
Contains exported statistical output tables in CSV format (compatible with Excel) and plain-text model summaries:
* **Data Quality & Preprocessing:** Checks on missing values, photometric band frequencies, fainter-than observations, and preprocessing summaries (`R_Studio_*.csv`, `missing_data_values_from_R.csv`).
* **Exploratory Data Analysis (EDA):** Descriptive statistics, annual summaries, and observer frequency counts (`EDA_*.csv`).
* **Regression Results:** Coefficients, metrics, predictions, train/test summaries, and text model summaries for both linear and harmonic regression (`linear_regression_*`, `harmonic_regression_*`).
* **K-Means Clustering Results:** Cluster centers, profiles, diagnostics, model summary, and per-observation cluster assignments (`kmeans_*`, `k_means_*`).

### 4. `Images_results/`
Contains all plot images (`.png`) generated in RStudio:
* **Light Curves & EDA:** Visual light curve, magnitude distribution, magnitude vs. Julian date, annual observation counts, magnitude by year, and phase-folded light curve (`01_` to `06_*.png`).
* **Regression Diagnostics:** Actual vs. predicted plot for linear regression, plus Q-Q and residual plots for harmonic regression.
* **K-Means Clustering Plots:** Phase-magnitude cluster visualization, cluster mean magnitudes, elbow method plot, and silhouette score plot.
