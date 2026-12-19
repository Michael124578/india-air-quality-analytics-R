## ------------------------------------------------------ ##
## | BIG DATA FINAL PROJECT: INDIA AIR QUALITY ANALYSIS | ##
## ------------------------------------------------------ ##

# ================== #
# | 1. DATA IMPORT | #
# ================== #

# 1.1. Set Working Directory & Import csv Dataset File
setwd("D:/MICHAEL/PDFs/ASU/Senior-2/Fall 2026/Big-Data Analytics [CSE486]/Project")
getwd()

# 1.2. Define Custom NA Tokens & Read CSV File
na_tokens <- c("", " ", "NA", "N/A", "#N/A", "na", "n/a", "NaN", "NULL", "null", "None", "none", "-", "--", "?", "Not Available", "Unknown")

# 1.3. Read CSV File with Custom NA Tokens, Header, and Encoding
Df <- read.csv("data.csv", na.strings = na_tokens, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "latin1")



# ========================= #
# | 2. DATA PREPROCESSING | #
# ========================= #

# 2.1. Initial Inspection
# • Inspect the dataset structure, dimensions, data types, summary statistics, and missing-value percentages to identify potential
# data-quality issues and determine the preprocessing operations required.
dim(Df)                                                                         # 435,742 rows x 13 columns.
names(Df)
str(Df)
summary(Df)
round(colMeans(is.na(Df)) * 100, 2)

# 2.2. Audit Row-Count Tracker
# • Audit tracker is therefore created to monitor dataset dimensions after each major preprocessing stage and quantify data loss.
audit <- data.frame(Step = "0. Raw dataset", Rows = nrow(Df), Cols = ncol(Df))  # 435,742 rows x 13 columns
log_step <- function(audit_df, step_name, data_df) {
  rbind(audit_df, data.frame(
    Step = step_name,
    Rows = nrow(data_df),
    Cols = ncol(data_df)
  ))
}

# 2.3. Exact Duplicate Detection & Removal
# • The dataset may contain completely identical observations, which would unintentionally give repeated records additional weight.
# > Identify and remove exact duplicate rows while retaining the first occurrence of each observation.
cat("Exact duplicate rows:", sum(duplicated(Df)), "\n")                         # Exact duplicate rows: 674
Df <- Df[!duplicated(Df), ]
audit <- log_step(audit, "1. After removing duplicates", Df)                    # 435,068 rows x 13 columns

# 2.4. Drop Sparse / Redundant Columns Using NULL
# • stn_code: 144,077 NAs = 33.06% - not required for the selected analysis
# • sampling_date: inconsistent text format, redundant with the retained date column.
# • agency: 149,481 NAs = 34.30% - not required for the intended analysis.
# • spm: 237,387 NAs = 54.48% - additional pollutant measurement excluded from the selected scope.
# • location_monitoring_station: 27,491 NAs = 6.31% - detailed station information not required because the location column is retained.
# • pm2_5: 426,428 NAs = 97.86% - too much missing data, so this attribute is neglected.
# > Remove these columns to reduce dimensionality and retain only the features relevant to the analysis.
Df$stn_code                    <- NULL
Df$sampling_date               <- NULL
Df$agency                      <- NULL
Df$spm                         <- NULL
Df$location_monitoring_station <- NULL
Df$pm2_5                       <- NULL
audit <- log_step(audit, "2. After dropping sparse/redundant columns", Df)      # 435,068 rows x 7 columns

# 2.5. Whitespace Trimming, Numeric Coercion & ISO Date Parsing
# • Text columns may contain leading/trailing whitespace, causing identical categories to be interpreted as different values.
# • Pollutant measurements may be stored as character strings.
# • Dates need a consistent Date representation for temporal analysis.
# > trimws(): Remove unnecessary leading/trailing whitespace.
# > as.numeric(): Convert pollutant measurements into numeric values.
# > as.Date(): Parse dates using the ISO format YYYY-MM-DD.
Df$state    <- trimws(Df$state)
Df$location <- trimws(Df$location)
Df$type     <- trimws(Df$type)
Df$date     <- trimws(Df$date)
Df$so2      <- as.numeric(Df$so2)
Df$no2      <- as.numeric(Df$no2)
Df$rspm     <- as.numeric(Df$rspm)
Df$date     <- as.Date(Df$date, format = "%Y-%m-%d")

# 2.6. Drop Rows with Missing Key Fields or All 3 Pollutants
# • Observations with missing dates cannot be used reliably in temporal analysis.
# • Missing locations or states prevent reliable geographical comparisons.
# • Observations with all three pollutant measurements missing provide no useful pollution information.
# > Remove observations missing essential identification/temporal fields, followed by observations with no available pollutant 
# measurements.
Df    <- Df[!is.na(Df$date) & !is.na(Df$location) & !is.na(Df$state), ]
audit <- log_step(audit, "3. After dropping missing date/state/location", Df)   # 435,061 rows x 7 columns
Df    <- Df[!(is.na(Df$so2) & is.na(Df$no2) & is.na(Df$rspm)), ]
audit <- log_step(audit, "4. After all-NA filtering", Df)                       # 430,786 rows x 7 columns

# 2.7. Standardize Inconsistent Labels
# • Different labels may represent the same state or pollution-area category.
# For example:
# - Uttaranchal and Uttarakhand refer to the same state.
# - Orissa and Odisha refer to the same state.
# - Industrial and Industrial Areas represent the same area type.
# - Sensitive and Sensitive Areas represent the same category.
# - RIRUO is standardized as Mixed Area.
# • Additionally, missing type values are explicitly assigned "Unknown".
# > Standardize equivalent labels to prevent artificial categories and ensure consistent categorical analysis.
Df$state[Df$state == "Uttaranchal"] <- "Uttarakhand"
Df$state[Df$state == "Orissa"]      <- "Odisha"
Df$state[Df$state == "Pondicherry"] <- "Puducherry"                             # 37 states -> 33 states
Df$type[Df$type == "Industrial"]                         <- "Industrial Area"
Df$type[Df$type == "Industrial Areas"]                   <- "Industrial Area"
Df$type[Df$type == "Residential, Rural and other Areas"] <- "Residential"
Df$type[Df$type == "Residential and others"]             <- "Residential"
Df$type[Df$type == "Sensitive"]                          <- "Sensitive Area"
Df$type[Df$type == "Sensitive Areas"]                    <- "Sensitive Area"
Df$type[Df$type == "RIRUO"]                              <- "Mixed Area"        
Df$type[is.na(Df$type)]                                  <- "Unknown"           # 10 types -> 5 types

# 2.8. City Name Casing & Lookup-Map Standardization
# • The location column may contain inconsistent capitalization, alternative city names, spelling variations, and typographical 
# errors.
# For example:
# Bombay -> Mumbai
# Madras -> Chennai
# Calcutta -> Kolkata
# Cochin -> Kochi
# Baroda -> Vadodara
# Trivandrum -> Thiruvananthapuram
# > First, standardize capitalization using toTitleCase().
# > Then, use a lookup map to unify known alternative spellings and city names into their standardized representations.
Df$location <- tools::toTitleCase(tolower(Df$location))
loc_map <- c(
  "Vishakhapatnam"  = "Visakhapatnam",
  "Sibsagar"        = "Sivasagar",
  "Silcher"         = "Silchar",
  "Bhilai Nagar"    = "Bhilai",
  "Panjim"          = "Panaji",
  "Baroda"          = "Vadodara",
  "Anklesvar"       = "Ankleshwar",
  "Yamuna Nagar"    = "Yamunanagar",
  "Cochin"          = "Kochi",
  "Kotttayam"       = "Kottayam",
  "Trivendrum"      = "Thiruvananthapuram",
  "Trivandrum"      = "Thiruvananthapuram",
  "Bombay"          = "Mumbai",
  "Chandarpur"      = "Chandrapur",
  "Aurangabad (Ms)" = "Aurangabad",
  "Bhubaneshwar"    = "Bhubaneswar",
  "Pondichery"      = "Puducherry",
  "Pondicherry"     = "Puducherry",
  "Madras"          = "Chennai",
  "Turicorin"       = "Thoothukudi",
  "Tuticorin"       = "Thoothukudi",
  "Dehradoon"       = "Dehradun",
  "Gajroula"        = "Gajraula",
  "Calcutta"        = "Kolkata",
  "Durgapur (Wb)"   = "Durgapur"
)
matched <- Df$location %in% names(loc_map)
Df$location[matched] <- loc_map[Df$location[matched]]                           # 304 locations -> 276 locations

# 2.9. Handle Impossible Negative Values
# • Pollutant concentrations cannot have physically meaningful negative values.
# • Such values may indicate measurement, recording, or data-entry errors.
# > Replace negative measurements with NA rather than multiplying by -1, because their actual positive concentrations cannot be
# > determined reliably.
Df$so2[Df$so2 < 0]   <- NA
Df$no2[Df$no2 < 0]   <- NA
Df$rspm[Df$rspm < 0] <- NA

# 2.10. Tukey Extreme Outlier Removal Across All 3 Pollutants
# • Pollutant measurements may contain unusually high observations that could represent extreme values or measurement errors.
# > Apply the upper Tukey fence (Q3 + 3*IQR) to identify extreme outliers.
# > The multiplier 3 is used to focus on extreme observations rather than removing every moderately unusual measurement.
valid_ranges <-
  (is.na(Df$rspm) | Df$rspm <= quantile(Df$rspm, 0.75, na.rm = TRUE) + 3 * IQR(Df$rspm, na.rm = TRUE)) &
  (is.na(Df$so2)  | Df$so2  <= quantile(Df$so2,  0.75, na.rm = TRUE) + 3 * IQR(Df$so2,  na.rm = TRUE)) &
  (is.na(Df$no2)  | Df$no2  <= quantile(Df$no2,  0.75, na.rm = TRUE) + 3 * IQR(Df$no2,  na.rm = TRUE))
Df <- Df[valid_ranges, ]
audit <- log_step(audit, "5. After Tukey Q3 + 3*IQR outlier removal", Df)       # 417,099 rows x 7 columns

# 2.11. Impute Missing Numeric Pollutants With Column Median
# • Some pollutant measurements remain missing after removing impossible negative values and extreme observations.
# > Replace missing values with the corresponding pollutant median.
# < The median is less sensitive to extreme values than the mean, making it more suitable for potentially right-skewed pollutant
# distributions >
Df$so2[is.na(Df$so2)]   <- median(Df$so2,  na.rm = TRUE)
Df$no2[is.na(Df$no2)]   <- median(Df$no2,  na.rm = TRUE)
Df$rspm[is.na(Df$rspm)] <- median(Df$rspm, na.rm = TRUE)

# 2.12. Date Feature Extraction
# • Pollution levels may vary across years, months, and seasons due to changing environmental and weather conditions.
# > Extract Year and Month from the original date column, then classify each observation into one of four seasons.
Df$Year   <- as.numeric(format(Df$date, "%Y"))
Df$Month  <- as.numeric(format(Df$date, "%m"))
Df$Season <- ifelse(Df$Month %in% c(12, 1, 2), "Winter",
                    ifelse(Df$Month %in% c(3, 4, 5), "Summer",
                           ifelse(Df$Month %in% c(6, 7, 8, 9), "Monsoon", "Post-Monsoon")))   # 417,099 rows x 10 columns

# 2.13. Feature Engineering: Pollution Level
# • Convert continuous RSPM measurements into meaningful pollution categories to simplify interpretation, comparison, and categorical
# visualization.
# • Classification:
# RSPM <= 60       -> Good
# RSPM <= 100      -> Moderate
# RSPM > 100       -> Poor
# > Thresholds follow India's CPCB NAAQS limits for PM10/RSPM (60 ug/m3 annual, 100 ug/m3 24-hour).
Df$Pollution_Level <- ifelse(Df$rspm <= 60, "Good",
                             ifelse(Df$rspm <= 100, "Moderate", "Poor"))
audit <- log_step(audit, "6. After feature engineering", Df)                    # 417,099 rows x 11 columns

# 2.14. Convert Categorical Columns Back to Factors
# • Categorical variables may be stored as character columns after cleaning and label standardization.
# > Convert categorical columns into factors for appropriate statistical analysis, visualization, and modeling.
# > droplevels() removes unused factor levels remaining after filtering.
Df$state           <- as.factor(Df$state)
Df$location        <- as.factor(Df$location)
Df$type            <- as.factor(Df$type)
Df$Pollution_Level <- factor(Df$Pollution_Level, levels = c("Good", "Moderate", "Poor"))
Df$Season          <- factor(Df$Season, levels = c("Winter", "Summer", "Monsoon", "Post-Monsoon"))
Df <- droplevels(Df)

# 2.15. Z-Score Scaling of Pollutants
# • The three pollutant variables may have different numerical ranges and scales, which can affect scale-sensitive algorithms.
# > Apply Z-score standardization:
# Z = (X - mean(X)) / sd(X)
# This transforms each pollutant to approximately zero mean and unit standard deviation.
pollutants_scaled <- scale(Df[, c("so2", "no2", "rspm")])

# 2.16. Final Check
# • Verify that preprocessing was successfully completed and that the resulting dataset has the expected structure, distributions,
# categorical levels, dimensions, and missing-value status.
dim(Df)                     # 417,099 rows x 11 columns
str(Df)
summary(Df)
table(Df$type)              # Industrial Area: 138,830 , Mixed Area: 1,292 , Residential: 257,839 , Sensitive Area: 14,475 , Unknown: 4,663
table(Df$Pollution_Level)   # Good: 110,950 , Moderate: 144,176 , Poor: 161,973
print(audit)
colSums(is.na(Df))          # all columns with 0 NA value



# ====================================== #
# | 3. EXPLORATORY DATA ANALYSIS (EDA) | #
# ====================================== #

# 3.1. Distribution Analysis: Histograms & Density Curves
# • Pollutant concentrations are typically right-skewed rather than normally distributed.
# > Plot probability histograms overlaid with kernel density curves for SO2, NO2, and RSPM to inspect skewness and spread.
par(mfrow = c(1, 3))

br_so2 <- seq(0, ceiling(max(Df$so2) / 2) * 2, by = 2)
h_so2  <- hist(Df$so2, breaks = br_so2, plot = FALSE)
d_so2  <- density(Df$so2)
hist(Df$so2, prob = TRUE, col = "lightblue", xlim = c(0, 42),
     ylim = c(0, max(h_so2$density, d_so2$y) * 1.1), breaks = br_so2,
     main = "SO2 Distribution", xlab = "SO2 (ug/m3)")
lines(d_so2, col = "red", lwd = 2)

br_no2 <- seq(0, ceiling(max(Df$no2) / 5) * 5, by = 5)
h_no2  <- hist(Df$no2, breaks = br_no2, plot = FALSE)
d_no2  <- density(Df$no2)
hist(Df$no2, prob = TRUE, col = "lightgreen", xlim = c(0, 90),
     ylim = c(0, max(h_no2$density, d_no2$y) * 1.1), breaks = br_no2,
     main = "NO2 Distribution", xlab = "NO2 (ug/m3)")
lines(d_no2, col = "blue", lwd = 2)

br_rspm <- seq(0, ceiling(max(Df$rspm) / 10) * 10, by = 10)
h_rspm  <- hist(Df$rspm, breaks = br_rspm, plot = FALSE)
d_rspm  <- density(Df$rspm)
hist(Df$rspm, prob = TRUE, col = "yellow", xlim = c(0, 400),
     ylim = c(0, max(h_rspm$density, d_rspm$y) * 1.1), breaks = br_rspm,
     main = "RSPM Distribution", xlab = "RSPM (ug/m3)")
lines(d_rspm, col = "darkred", lwd = 2)

# 3.2. Spread & Group Comparison: Boxplots
# • Visual inspection of quartiles and whiskers confirms post-cleaning spread and compares NO2 across land-use zones.
# > Generate individual pollutant boxplots and a grouped boxplot of NO2 by area type.
par(mfrow = c(1, 3))
boxplot(Df$so2,  col = "lightblue",  main = "SO2 Boxplot",  ylab = "SO2 (ug/m3)")
boxplot(Df$no2,  col = "lightgreen", main = "NO2 Boxplot",  ylab = "NO2 (ug/m3)")
boxplot(Df$rspm, col = "lightcoral", main = "RSPM Boxplot", ylab = "RSPM (ug/m3)")

par(mfrow = c(1, 1))
boxplot(no2 ~ type, data = Df, col = rainbow(length(levels(Df$type))),
        ylim = c(0, 95), main = "NO2 Levels by Area Type",
        xlab = "Area Type", ylab = "NO2 (ug/m3)", cex.axis = 0.72)

# 3.3. Area Type Breakdown: Pie Chart & Barplot
# • Monitoring coverage and average particulate pollution may differ substantially by land-use category.
# > Plot the share of records per area type and compare mean RSPM across area types.
type_counts <- table(Df$type)
pct  <- round(type_counts / sum(type_counts) * 100, 1)
lbls <- paste0(names(type_counts), " ", pct, "%")
pie(type_counts, labels = lbls, col = rainbow(length(lbls)),
    main = "Distribution of Monitoring Area Types")                             # Residential: 61.8% | Industrial: 33.3%

avg_rspm_type <- aggregate(Df$rspm, list(Df$type), mean)
barplot(avg_rspm_type$x, names.arg = avg_rspm_type$Group.1, col = "steelblue",
        ylim = c(0, max(avg_rspm_type$x) * 1.15),
        main = "Average RSPM by Area Type", ylab = "Average RSPM (ug/m3)",
        las = 1, cex.names = 0.72)

# 3.4. Temporal Trends: Monthly Barplot & Annual Line Plot
# • Air pollution in India is strongly influenced by monsoon washout, winter inversions, and long-term fuel regulations.
# > Aggregate mean RSPM by month and mean SO2/NO2 by year (1987-2015) to visualize seasonal and multi-decade trends.
avg_rspm_month <- aggregate(Df$rspm, list(Df$Month), mean)
barplot(avg_rspm_month$x, names.arg = avg_rspm_month$Group.1, col = "orange",
        ylim = c(0, max(avg_rspm_month$x) * 1.15),
        main = "Average RSPM per Month", xlab = "Month", ylab = "Average RSPM (ug/m3)")

avg_so2_year <- aggregate(Df$so2, list(Df$Year), mean)
avg_no2_year <- aggregate(Df$no2, list(Df$Year), mean)
plot(avg_no2_year$Group.1, avg_no2_year$x, type = "l", col = "blue", lwd = 2,
     ylim = c(0, max(avg_no2_year$x, avg_so2_year$x) + 10),
     main = "Annual Trend of Average SO2 & NO2", xlab = "Year", ylab = "Concentration (ug/m3)")
lines(avg_so2_year$Group.1, avg_so2_year$x, col = "red", lwd = 2)
legend("topright", legend = c("NO2", "SO2"), col = c("blue", "red"), lwd = 2)

# 3.5. Top 10 Most Polluted States: Dot Chart
# • Identifying the highest-RSPM states highlights regional pollution hotspots (especially the Indo-Gangetic Plain).
# > Rank states by mean RSPM and display the top 10 using a Cleveland dot chart.
avg_rspm_state <- aggregate(Df$rspm, list(Df$state), mean)
top10_states   <- avg_rspm_state[order(avg_rspm_state$x, decreasing = TRUE), ][1:10, ]
print(top10_states)                                                             # #1 Uttar Pradesh (165.32), #2 Jharkhand (164.77), #3 Punjab (159.34), #4 Delhi (148.06)

top10_states <- top10_states[order(top10_states$x), ]
dotchart(top10_states$x, labels = top10_states$Group.1, cex = 0.8,
         col = "darkred", pch = 19,
         main = "Top 10 States by Average RSPM", xlab = "Average RSPM (ug/m3)")

# 3.6. Pollutant Relationship: Scatter Plot & Pearson Correlation Matrix
# • Plotting all 417,099 points causes severe overplotting, while correlation quantifies linear co-movement across variables.
# > Draw a reproducible 5,000-row random sample for the SO2 vs NO2 scatter plot and compute the 5x5 correlation matrix.
set.seed(42)
sample_idx <- sample(1:nrow(Df), 5000)
Df_sample  <- Df[sample_idx, ]

plot(Df_sample$so2, Df_sample$no2, xlim = c(0, 42), ylim = c(0, 90),
     col = "darkblue", pch = 16, cex = 0.5,
     main = "SO2 vs NO2 (5,000-Row Sample)", xlab = "SO2 (ug/m3)", ylab = "NO2 (ug/m3)")

cor_matrix <- round(cor(Df[, c("so2", "no2", "rspm", "Year", "Month")]), 3)
print(cor_matrix)                                                               # so2-no2: 0.383 | no2-rspm: 0.350 | so2-rspm: 0.193 | so2-Year: -0.176



# ========================= #
# | 4. HYPOTHESIS TESTING | #
# ========================= #

# 4.1. Welch Two-Sample t-Test (Industrial Area vs. Residential NO2)
# • H0: Mean NO2 (Industrial Area) == Mean NO2 (Residential).
# • H1: Mean NO2 (Industrial Area) != Mean NO2 (Residential).
# > Run Welch's t-test (handles unequal group sizes and variances) to verify whether Industrial NO2 is significantly higher.
t_result <- t.test(Df$no2[Df$type == "Industrial Area"],
                   Df$no2[Df$type == "Residential"])
print(t_result)                                                                 # t = 83.038, df = 252,533, p < 2.2e-16 | Industrial: 26.94 vs Residential: 22.91 (+4.03)

# 4.2. One-Way ANOVA & Tukey HSD Across All 5 Area Types
# • H0: Mean NO2 is equal across all 5 Area Types.
# • H1: At least one Area Type has a significantly different mean NO2.
# > Fit One-Way ANOVA followed by Tukey's HSD post-hoc test to identify which specific pairs differ.
anova_model <- aov(no2 ~ type, data = Df)
summary(anova_model)                                                            # F(4, 417094) = 2364, p < 2e-16
TukeyHSD(anova_model)                                                           # All 10 pairwise comparisons significant (p adj = 0)



# =================================== #
# | 5. MACHINE LEARNING PREPARATION | #
# =================================== #

# 5.1. Reproducible 80/20 Train-Test Split
# • Evaluating predictive accuracy on unseen observations prevents overfitting and measures generalization.
# > Fix random seed (123) and partition Df into 80% training and 20% testing subsets.
set.seed(123)
train_idx <- sample(1:nrow(Df), 0.8 * nrow(Df))
train_set <- Df[train_idx, ]
test_set  <- Df[-train_idx, ]
cat("Training rows:", nrow(train_set), "| Testing rows:", nrow(test_set), "\n") # Training: 333,679 (80%) | Testing: 83,420 (20%)



# ================================== #
# | 6. MULTIPLE LINEAR REGRESSION  | #
# ================================== #

# 6.1. Model Fitting & Test-Set Evaluation
# • Predict continuous RSPM from gaseous pollutants (SO2, NO2), area type, and season (Baseline: Industrial Area, Winter).
# > Fit OLS regression on train_set and compute out-of-sample RMSE, MAE, and R-Squared on test_set.
lm_model <- lm(rspm ~ so2 + no2 + type + Season, data = train_set)
summary(lm_model)                                                               # F = 6389, p < 2e-16 | Train R2 = 0.1470 | RSE = 59.66

preds <- predict(lm_model, newdata = test_set)
rmse  <- sqrt(mean((test_set$rspm - preds)^2))
mae   <- mean(abs(test_set$rspm - preds))
r2    <- 1 - sum((test_set$rspm - preds)^2) / sum((test_set$rspm - mean(test_set$rspm))^2)
cat(sprintf("Test RMSE: %.2f | Test MAE: %.2f | Test R-Squared: %.4f\n",
            rmse, mae, r2))                                                     # Test RMSE: 59.92 | Test MAE: 44.65 | Test R-Squared: 0.1442



# ========================= #
# | 7. K-MEANS CLUSTERING | #
# ========================= #

# 7.1. Unsupervised Clustering on Z-Score Scaled Pollutants (k = 3)
# • Group monitoring records into 3 pollution regimes using the Z-score standardized matrix created in Step 2.15.
# > Fit K-Means with k = 3, iter.max = 30, and nstart = 10 for stable centroid convergence.
set.seed(123)
km_model <- kmeans(pollutants_scaled, centers = 3, iter.max = 30, nstart = 10)

print(km_model$size)                                                            # C1: 76,378 (18.3%) | C2: 253,938 (60.9%) | C3: 86,783 (20.8%)
cluster_summary <- aggregate(Df[, c("so2", "no2", "rspm")],
                             by = list(Cluster = km_model$cluster), mean)
print(cluster_summary)                                                          # C1: Dust/RSPM (207.69) | C2: Baseline (73.39) | C3: Gas/SO2-NO2 (19.49 / 36.88)

bss_ratio <- km_model$betweenss / km_model$totss
cat(sprintf("K-Means Total Within-SS: %.2f | Variance Explained: %.2f%%\n",
            km_model$tot.withinss, bss_ratio * 100))                            # Total Within-SS: 614,683.51 | Variance Explained: 50.88%

# 7.2. External Validation & Cluster Visualization
# • Cross-tabulating unsupervised clusters against CPCB Pollution_Level validates whether clusters capture real severity tiers.
# > Print the contingency table and plot clusters with centroids on the 5,000-row sample.
print(table(Pollution_Level = Df$Pollution_Level, Cluster = km_model$cluster))  # C1 is 99.6% Poor; C2 captures 89.1% of Good

plot(Df$no2[sample_idx], Df$rspm[sample_idx],
     col = km_model$cluster[sample_idx], pch = 16, cex = 0.6,
     xlim = c(0, 90), ylim = c(0, 400),
     main = "K-Means Clusters: NO2 vs RSPM (5,000-Row Sample)",
     xlab = "NO2 (ug/m3)", ylab = "RSPM (ug/m3)")
points(cluster_summary$no2, cluster_summary$rspm, col = "white", pch = 19, cex = 2.4)
points(cluster_summary$no2, cluster_summary$rspm, col = 1:3,     pch = 8,  cex = 1.8, lwd = 2)
legend("topright", legend = paste("Cluster", 1:3), col = 1:3, pch = 16)



# ======================================== #
# | 8. TIME SERIES FORECASTING (SARIMA)  | #
# ======================================== #

# 8.0. Load Required Time Series Packages (install once if missing)
# • Required by the course Time Series lab workflow: zoo (rolling stats), tseries (ADF test), forecast (Arima/forecast).
# > Load libraries (run install.packages(c("zoo", "tseries", "forecast")) once in console if not installed).
##### install.packages(c("zoo", "tseries", "forecast"))
library(zoo)
library(tseries)
library(forecast)

# 8.1. Step 1: Build Equally Spaced Monthly Time Series (2004-2015)
# • Earlier years (1987-2003) have sparse RSPM coverage; 2004-2015 provides 12 full years (144 continuous monthly points).
# > Aggregate monthly national mean RSPM, ensure no missing months, convert to ts(..., frequency = 12), and plot.
Df_ts <- Df[Df$Year >= 2004 & Df$Year <= 2015, ]
monthly_rspm <- aggregate(rspm ~ Year + Month, data = Df_ts, FUN = mean)

full_grid <- expand.grid(Month = 1:12, Year = 2004:2015)
monthly_rspm <- merge(full_grid, monthly_rspm, by = c("Year", "Month"), all.x = TRUE)
monthly_rspm <- monthly_rspm[order(monthly_rspm$Year, monthly_rspm$Month), ]
monthly_rspm$rspm <- na.approx(monthly_rspm$rspm, rule = 2)

ts_rspm <- ts(monthly_rspm$rspm, start = c(2004, 1), frequency = 12)
plot(ts_rspm, type = "l", col = "blue", lwd = 2,
     main = "Monthly National Average RSPM (2004-2015)",
     xlab = "Year", ylab = "Average RSPM (ug/m3)")

# 8.2. Step 2: Check Stationarity (Rolling Mean/SD + ADF Test + Differencing)
# • ARIMA requires a stationary series (constant mean and variance over time).
# > Apply the lab stationarity helper (12-month rolling mean/SD + Augmented Dickey-Fuller test) to original and differenced series.
stationarize_series <- function(series, title_text = "Time Series") {
  cat("\n=================================================\n")
  cat("Checking stationarity for:", title_text, "\n")
  cat("=================================================\n")
  roll_mean <- rollmean(series, k = 12, fill = NA)
  roll_sd   <- rollapply(series, width = 12, FUN = sd, fill = NA)
  
  plot(series, type = "l", col = "blue",
       main = paste("Rolling Mean & SD -", title_text),
       xlab = "Year", ylab = "RSPM (ug/m3)")
  lines(roll_mean, col = "red", lwd = 2)
  lines(roll_sd,   col = "green", lwd = 2)
  legend("topleft", legend = c("Original", "Rolling Mean", "Rolling SD"),
         col = c("blue", "red", "green"), lty = 1, lwd = 2, cex = 0.8)
  
  adf <- adf.test(na.omit(series))
  cat("ADF Statistic:", adf$statistic, "| p-value:", adf$p.value, "\n")
  print(adf)
}

stationarize_series(ts_rspm, "Original Monthly RSPM")
simple_diff <- diff(ts_rspm)
stationarize_series(simple_diff, "First Difference (Lag 1)")

# 8.3. Step 3: Plot ACF & PACF to Inspect Autocorrelation & Seasonality
# • Significant spikes at lag 12 confirm annual seasonality and guide (p, d, q)(P, D, Q)[12] selection.
# > Plot ACF and PACF side by side on the first-differenced series.
par(mfrow = c(1, 2))
acf(simple_diff,  main = "ACF - First Differenced RSPM")
pacf(simple_diff, main = "PACF - First Differenced RSPM")
par(mfrow = c(1, 1))

# 8.4. Step 4 & 5: Fit Seasonal ARIMA Model & Forecast Next 2 Years (2016-2017)
# • Fit SARIMA(0,1,1)(0,1,1)[12] matching the lab workflow (d=1 trend differencing, D=1 seasonal differencing).
# > Inspect accuracy metrics (RMSE, MAE, MAPE, AIC), forecast 24 months ahead, and plot Actual vs Fitted & Forecast.
ts_model <- Arima(ts_rspm, order = c(0, 1, 1), seasonal = c(0, 1, 1))
summary(ts_model)

future_rspm <- forecast(ts_model, h = 24)
plot(future_rspm,
     main = "24-Month RSPM Forecast (SARIMA)",
     xlab = "Year", ylab = "Average RSPM (ug/m3)")

plot(ts_rspm, col = "blue", lwd = 2,
     xlim = c(2004, 2018),
     ylim = range(c(ts_rspm, fitted(ts_model), future_rspm$mean), na.rm = TRUE),
     main = "Actual vs Fitted & 2-Year Forecast (RSPM)",
     xlab = "Year", ylab = "Average RSPM (ug/m3)")
lines(fitted(ts_model), col = "green", lwd = 2)
lines(future_rspm$mean, col = "red",   lwd = 2)
legend("topleft", legend = c("Actual", "Fitted", "Forecast (2016-2017)"),
       col = c("blue", "green", "red"), lty = 1, lwd = 2, cex = 0.8)


# ============================== #
# | 9. EXPORT CLEANED DATASET  | #
# ============================== #

# 9.1. Save Preprocessed Dataset to CSV
# • Export the final 417,099 x 11 cleaned dataset without row index numbers for reproducibility and submission.
# > Write Df to india_air_quality_clean.csv in the working directory.
write.csv(Df, "india_air_quality_clean.csv", row.names = FALSE)