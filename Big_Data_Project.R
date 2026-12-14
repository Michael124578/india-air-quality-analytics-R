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
na_tokens <- c("", " ", "NA", "N/A", "#N/A", "na", "n/a", "NaN",
               "NULL", "null", "None", "none", "-", "--", "?",
               "Not Available", "Unknown")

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
Df$so2  <- as.numeric(Df$so2)
Df$no2  <- as.numeric(Df$no2)
Df$rspm <- as.numeric(Df$rspm)
Df$date <- as.Date(Df$date, format = "%Y-%m-%d")

# 2.6. Drop Rows with Missing Key Fields or All 3 Pollutants
# • Observations with missing dates cannot be used reliably in temporal analysis.
# • Missing locations or states prevent reliable geographical comparisons.
# • Observations with all three pollutant measurements missing provide no useful pollution information.
# > Remove observations missing essential identification/temporal fields, followed by observations with no available pollutant 
# measurements.
Df <- Df[!is.na(Df$date) & !is.na(Df$location) & !is.na(Df$state), ]
audit <- log_step(audit, "3. After dropping missing date/state/location", Df)   # 435,061 rows x 7 columns
Df <- Df[!(is.na(Df$so2) & is.na(Df$no2) & is.na(Df$rspm)), ]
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
Df$Year  <- as.numeric(format(Df$date, "%Y"))
Df$Month <- as.numeric(format(Df$date, "%m"))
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