
# Project: The Digital Health Divide
# Author: Tahereh Tatarijeh
# Data source: Eurostat
# Dataset: isoc_ci_ac_i
# Reference year: 2025
# Date of extraction: 2026-11-27

# 1. Import raw data
raw_data <- read.csv(
  "03_Data/isoc_ci_ac_i__custom_24516269_linear.csv",
  stringsAsFactors = FALSE
)

# 2. Inspect data structure
dim(raw_data)
names(raw_data)
str(raw_data)

# 3. Assess missing values
sum(is.na(raw_data$OBS_VALUE))

table(raw_data$indic_is,
      is.na(raw_data$OBS_VALUE))

table(raw_data$ind_type,
      is.na(raw_data$OBS_VALUE))

# 4. Assess data quality flags
table(raw_data$OBS_FLAG, useNA = "always")

table(raw_data$OBS_FLAG,
      is.na(raw_data$OBS_VALUE))

# 5. Create dataset with available observations
clean_data <- subset(raw_data, !is.na(OBS_VALUE))

# 6. Check duplicate observations
sum(duplicated(clean_data[
  c("geo", "ind_type", "indic_is",
    "TIME_PERIOD", "unit")
]))

# 7. Check valid percentage range
sum(clean_data$OBS_VALUE < 0 |
      clean_data$OBS_VALUE > 100)

# 8. Check geographical coverage
sort(unique(clean_data$geo))
length(unique(clean_data$geo))

# 9. Export cleaned data
write.csv(
  clean_data,
  "03_Data/eurostat_2025_clean.csv",
  row.names = FALSE
)
