## ------------------------------------------------------ ##
## | BIG DATA FINAL PROJECT: INDIA AIR QUALITY ANALYSIS | ##
## ------------------------------------------------------ ##

# ================== #
# | 1. DATA IMPORT | #
# ================== #

# 1. Set Working Directory & Import csv Dataset File
setwd("D:/MICHAEL/PDFs/ASU/Senior-2/Fall 2026/Big-Data Analytics [CSE486]/Project")
getwd()

na_tokens <- c("", " ", "NA", "N/A", "#N/A", "na", "n/a", "NaN",
               "NULL", "null", "None", "none", "-", "--", "?",
               "Not Available", "Unknown")

Df <- read.csv("data.csv", na.strings = na_tokens, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "latin1")