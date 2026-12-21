## ------------------------------------------------------- ##
## | PREPROCESSING DRAFT: SIMPLE EXPLORATION SCRATCHPAD  | ##
## ------------------------------------------------------- ##

# ================== #
# | 1. DATA IMPORT | #
# ================== #

# 1.1. Set Working Directory & Peek at Raw File
setwd("c:/Users/fadij/Downloads/R project")
getwd()

# Look at the first 5 raw lines (column names, quotes, NA style)
readLines("data.csv", n = 5)

# 1.2. Check Missing-Value Tokens in the Raw File
# Read once with na.strings = character(0) so R does NOT auto-convert anything to NA
raw <- read.csv("data.csv", na.strings = character(0), header = TRUE,
                stringsAsFactors = FALSE, fileEncoding = "latin1")

# Check what non-number text exists in each pollutant column
# (only "NA" shows up in all 5 columns)
table(raw$so2[is.na(suppressWarnings(as.numeric(raw$so2)))])
table(raw$no2[is.na(suppressWarnings(as.numeric(raw$no2)))])
table(raw$rspm[is.na(suppressWarnings(as.numeric(raw$rspm)))])
table(raw$spm[is.na(suppressWarnings(as.numeric(raw$spm)))])
table(raw$pm2_5[is.na(suppressWarnings(as.numeric(raw$pm2_5)))])

# Standard defensive list of 17 common missing-value placeholders
# (precautionary list, NOT 17 tokens found in data.csv)
na_tokens <- c("", " ", "NA", "N/A", "#N/A", "na", "n/a", "NaN", "NULL",
               "null", "None", "none", "-", "--", "?", "Not Available", "Unknown")

# Check which of those 17 tokens actually exist in the file
# (prints only "NA" -- the other 16 have 0 hits)
for (tok in na_tokens) {
  total <- 0
  for (col in names(raw)) {
    total <- total + sum(raw[[col]] == tok)
  }
  if (total >= 0) {
    cat(tok, "->", total, "times\n")
  }
}

rm(raw)   # free memory

# 1.3. Read CSV File with na_tokens & latin1 Encoding
Df <- read.csv("data.csv", na.strings = na_tokens, header = TRUE,
               stringsAsFactors = FALSE, fileEncoding = "latin1")



# ========================= #
# | 2. DATA PREPROCESSING | #
# ========================= #

# 2.1. First Look at the Data
dim(Df)                                   # 435,742 rows x 13 cols
names(Df)
head(Df, 5)
str(Df)
summary(Df)                               # 37 raw states, 304 raw locations, 10 types
colSums(is.na(Df))
round(colMeans(is.na(Df)) * 100, 2)


# 2.3. Exact Duplicates
sum(duplicated(Df))                       # 674 exact duplicate rows
head(Df[duplicated(Df), ], 5)             # peek at a few duplicate rows

Df <- Df[!duplicated(Df), ]
dim(Df)                                   # 435,068 rows x 13 cols

# 2.4. Drop Sparse / Unneeded Columns
colSums(is.na(Df))
round(colMeans(is.na(Df)) * 100, 2)       # pm2_5: 97.86%, spm: 54.45%, agency: 34.35%, stn_code: 33.12%
head(Df[, c("sampling_date", "date")], 10)  # sampling_date has messy format & repeats date

Df$stn_code                    <- NULL
Df$sampling_date               <- NULL
Df$agency                      <- NULL
Df$spm                         <- NULL
Df$location_monitoring_station <- NULL
Df$pm2_5                       <- NULL
names(Df)

# 2.5. Trim Spaces, Convert Numbers & Dates
# Check if any text column has leading/trailing spaces (all 0)
sum(Df$state    != trimws(Df$state),    na.rm = TRUE)
sum(Df$location != trimws(Df$location), na.rm = TRUE)
sum(Df$type     != trimws(Df$type),     na.rm = TRUE)
sum(Df$date     != trimws(Df$date),     na.rm = TRUE)

# Check current types and a few date values
str(Df)
head(unique(Df$date), 10)

# Apply fixes
Df$state    <- trimws(Df$state)
Df$location <- trimws(Df$location)
Df$type     <- trimws(Df$type)
Df$date     <- trimws(Df$date)
Df$so2      <- as.numeric(Df$so2)
Df$no2      <- as.numeric(Df$no2)
Df$rspm     <- as.numeric(Df$rspm)
Df$date     <- as.Date(Df$date, format = "%Y-%m-%d")

str(Df)
colSums(is.na(Df))                        # check if any new NAs appeared

# 2.6. Drop Rows with Missing Key Fields or All 3 Pollutants NA
sum(is.na(Df$date))                       # 7
sum(is.na(Df$location))                   # 3
sum(is.na(Df$state))                      # 0
sum(is.na(Df$date) | is.na(Df$location) | is.na(Df$state))  # 7 rows
sum(is.na(Df$so2) & is.na(Df$no2) & is.na(Df$rspm))         # 4,278 rows (4,275 left after dropping keys)

Df    <- Df[!is.na(Df$date) & !is.na(Df$location) & !is.na(Df$state), ]
Df    <- Df[!(is.na(Df$so2) & is.na(Df$no2) & is.na(Df$rspm)), ]
dim(Df)                                   # 430,786 rows x 7 cols

# 2.7. Fix Inconsistent Labels (state & type)
# List all states and types to spot old names, duplicates, and NAs
length(unique(Df$state))                  # 34 left here (Uttaranchal still present; raw had 37)
sort(unique(Df$state))
table(Df$state)

length(unique(Df$type))                   # 10 labels + NA
table(Df$type, useNA = "ifany")

# Apply fixes
Df$state[Df$state == "Uttaranchal"] <- "Uttarakhand"
Df$state[Df$state == "Orissa"]      <- "Odisha"
Df$state[Df$state == "Pondicherry"] <- "Puducherry"

Df$type[Df$type == "Industrial"]                         <- "Industrial Area"
Df$type[Df$type == "Industrial Areas"]                   <- "Industrial Area"
Df$type[Df$type == "Residential, Rural and other Areas"] <- "Residential"
Df$type[Df$type == "Residential and others"]             <- "Residential"
Df$type[Df$type == "Sensitive"]                          <- "Sensitive Area"
Df$type[Df$type == "Sensitive Areas"]                    <- "Sensitive Area"
Df$type[Df$type == "RIRUO"]                              <- "Mixed Area"
Df$type[is.na(Df$type)]                                  <- "Unknown"

# Verify
length(unique(Df$state))                  # 33 states
sort(unique(Df$state))
length(unique(Df$type))                   # 5 area types
table(Df$type, useNA = "ifany")

# 2.8. Fix City Names (casing + old names + typos)
# Look at all city names sorted A-Z
length(unique(Df$location))               # 303 locations (raw had 304)
sort(unique(Df$location))

# Look at cities inside each state (makes Bombay/Mumbai, Madras/Chennai, typos jump out)
for (s in sort(unique(Df$state))) {
  cat("\nState:", s, "\n")
  print(sort(unique(Df$location[Df$state == s])))
}

# Fix capitalization first
# Simple loop over unique names (same result as toTitleCase on the whole column, just much faster)
old_names <- unique(Df$location)
new_names <- tools::toTitleCase(tolower(old_names))
for (i in 1:length(old_names)) {
  Df$location[Df$location == old_names[i]] <- new_names[i]
}
length(unique(Df$location))               # 300 locations after casing fix

# Map old names, spelling variants, typos, and state suffixes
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
Df$location[matched] <- loc_map[Df$location[matched]]

length(unique(Df$location))               # 276 locations
sort(unique(Df$location))

# 2.9. Check for Impossible Negative Values
summary(Df[, c("so2", "no2", "rspm")])
sum(Df$so2  < 0, na.rm = TRUE)            # 0
sum(Df$no2  < 0, na.rm = TRUE)            # 0
sum(Df$rspm < 0, na.rm = TRUE)            # 0

# Defensive fix (set any negative to NA)
Df$so2[Df$so2 < 0]   <- NA
Df$no2[Df$no2 < 0]   <- NA
Df$rspm[Df$rspm < 0] <- NA

# 2.10. Check & Remove Extreme Outliers (Tukey Q3 + 3*IQR)
summary(Df[, c("so2", "no2", "rspm")])

upper_so2  <- quantile(Df$so2,  0.75, na.rm = TRUE) + 3 * IQR(Df$so2,  na.rm = TRUE)
upper_no2  <- quantile(Df$no2,  0.75, na.rm = TRUE) + 3 * IQR(Df$no2,  na.rm = TRUE)
upper_rspm <- quantile(Df$rspm, 0.75, na.rm = TRUE) + 3 * IQR(Df$rspm, na.rm = TRUE)

upper_so2                                 # 39.8
upper_no2                                 # 86.8
upper_rspm                                # 400.0

sum(Df$so2  > upper_so2,  na.rm = TRUE)   # 7,189
sum(Df$no2  > upper_no2,  na.rm = TRUE)   # 5,543
sum(Df$rspm > upper_rspm, na.rm = TRUE)   # 2,304

valid_ranges <-
  (is.na(Df$rspm) | Df$rspm <= upper_rspm) &
  (is.na(Df$so2)  | Df$so2  <= upper_so2)  &
  (is.na(Df$no2)  | Df$no2  <= upper_no2)
Df <- Df[valid_ranges, ]
dim(Df)                                   # 417,099 rows x 7 cols
summary(Df[, c("so2", "no2", "rspm")])

# 2.11. Fill Remaining Missing Values with Median
sum(is.na(Df$so2))                        # 30,003
sum(is.na(Df$no2))                        # 11,852
sum(is.na(Df$rspm))                       # 33,173

median(Df$so2,  na.rm = TRUE)             # 8.0
median(Df$no2,  na.rm = TRUE)             # 21.2
median(Df$rspm, na.rm = TRUE)             # 89.0

Df$so2[is.na(Df$so2)]   <- median(Df$so2,  na.rm = TRUE)
Df$no2[is.na(Df$no2)]   <- median(Df$no2,  na.rm = TRUE)
Df$rspm[is.na(Df$rspm)] <- median(Df$rspm, na.rm = TRUE)

sum(is.na(Df$so2))                        # 0
sum(is.na(Df$no2))                        # 0
sum(is.na(Df$rspm))                       # 0

# 2.12. Create Year, Month & Season Columns
range(Df$date)                            # 1987-01-01 to 2015-12-31

Df$Year   <- as.numeric(format(Df$date, "%Y"))
Df$Month  <- as.numeric(format(Df$date, "%m"))
Df$Season <- ifelse(Df$Month %in% c(12, 1, 2), "Winter",
                    ifelse(Df$Month %in% c(3, 4, 5), "Summer",
                           ifelse(Df$Month %in% c(6, 7, 8, 9), "Monsoon", "Post-Monsoon")))
table(Df$Year)
table(Df$Season)

# 2.13. Create Pollution_Level Column (CPCB Rules)
# RSPM <= 60 -> Good | <= 100 -> Moderate | > 100 -> Poor
Df$Pollution_Level <- ifelse(Df$rspm <= 60, "Good",
                             ifelse(Df$rspm <= 100, "Moderate", "Poor"))
table(Df$Pollution_Level)                 # Good: 110,950 | Moderate: 144,176 | Poor: 161,973

# 2.14. Convert Text Categories to Factors
str(Df)

Df$state           <- as.factor(Df$state)
Df$location        <- as.factor(Df$location)
Df$type            <- as.factor(Df$type)
Df$Pollution_Level <- factor(Df$Pollution_Level, levels = c("Good", "Moderate", "Poor"))
Df$Season          <- factor(Df$Season, levels = c("Winter", "Summer", "Monsoon", "Post-Monsoon"))
Df <- droplevels(Df)

str(Df)

# 2.15. Z-Score Scaling of Pollutants
pollutants_scaled <- scale(Df[, c("so2", "no2", "rspm")])
summary(pollutants_scaled)

# 2.16. Final Check
dim(Df)                                   # 417,099 rows x 11 cols
str(Df)
summary(Df)
table(Df$type)
table(Df$Pollution_Level)
colSums(is.na(Df))                        # all 0
