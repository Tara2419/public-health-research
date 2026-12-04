
# The Digital Health Divide | Tahereh Tatarijeh
# Eurostat dataset: isoc_ci_ac_i
# Reference year: 2025 | Extracted: 2026-11-27

raw_data <- read.csv(
  "03_Data/isoc_ci_ac_i__custom_24516269_linear.csv",
  stringsAsFactors = FALSE
)

dim(raw_data)
names(raw_data)
str(raw_data)

sum(is.na(raw_data$OBS_VALUE))
table(raw_data$indic_is, is.na(raw_data$OBS_VALUE))
table(raw_data$ind_type, is.na(raw_data$OBS_VALUE))

table(raw_data$OBS_FLAG, useNA = "always")
table(raw_data$OBS_FLAG, is.na(raw_data$OBS_VALUE))

clean_data <- subset(raw_data, !is.na(OBS_VALUE))

sum(
  duplicated(clean_data[c("geo", "ind_type", "indic_is", "TIME_PERIOD", "unit")])
)
sum(clean_data$OBS_VALUE < 0 | clean_data$OBS_VALUE > 100)

sort(unique(clean_data$geo))
length(unique(clean_data$geo))

write.csv(
  clean_data,
  "03_Data/eurostat_2025_clean.csv",
  row.names = FALSE
)
