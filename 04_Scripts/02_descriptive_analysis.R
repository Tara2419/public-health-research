
# ==========================================
# STEP 66: DESCRIPTIVE DATA ANALYSIS
# ==========================================

# 1. Select individual-level data
country_data <- subset(
  clean_data,
  ind_type == "All individuals" &
    geo != "European Union - 27 countries (from 2020)"
)

# 2. Check dataset dimensions
cat("Dataset dimensions:\n")
print(dim(country_data))

# 3. Count observations by health indicator
cat("\nObservations by health indicator:\n")
print(table(country_data$indic_is))

# 4. Check countries included
cat("\nNumber of countries:\n")
print(length(unique(country_data$geo)))

cat("\nCountries included:\n")
print(sort(unique(country_data$geo)))

# ==========================================
# STEP 67: DESCRIPTIVE STATISTICS
# ==========================================

library(dplyr)

descriptive_stats <- country_data %>%
  group_by(indic_is) %>%
  summarise(
    N = sum(!is.na(OBS_VALUE)),
    Mean = mean(OBS_VALUE, na.rm = TRUE),
    SD = sd(OBS_VALUE, na.rm = TRUE),
    Median = median(OBS_VALUE, na.rm = TRUE),
    Minimum = min(OBS_VALUE, na.rm = TRUE),
    Maximum = max(OBS_VALUE, na.rm = TRUE)
  )

print(descriptive_stats)

# ==========================================
# STEP 68: COUNTRY COMPARISON
# ==========================================

# Create separate bar charts for each indicator

plot_indicator <- function(indicator_name, file_name, chart_title) {
  
  plot_data <- country_data[
    country_data$indic_is == indicator_name,
  ]
  
  plot_data <- plot_data[order(plot_data$OBS_VALUE), ]
  
  png(
    filename = file.path("06_Figures", file_name),
    width = 2400,
    height = 1600,
    res = 200
  )
  
  par(mar = c(10, 5, 4, 2))
  
  
  barplot(
    height = plot_data$OBS_VALUE,
    names.arg = plot_data$geo,
    col = rep(c("#AFCBE5", "#4F81BD"),
              length.out = nrow(plot_data)),
    las = 2,
    cex.names = 0.75,
    ylim = c(0, 100),
    ylab = "Percentage (%)",
    main = chart_title
  )
  
  
  dev.off()
}

# Chart 1: General health information



# Chart 2: Mental health information

plot_indicator(
  "Internet use: seeking information on mental health",
  "Figure_2_Mental_Health.png",
  "Internet Use for Mental Health Information"
)

# Chart 3: Physical health information

plot_indicator(
  "Internet use: seeking information on physical health",
  "Figure_3_Physical_Health.png",
  "Internet Use for Physical Health Information"
)

# Confirm exported figures

list.files("06_Figures", pattern = "^Figure_")

# STEP 68: Publication-quality figures

# Create output folder if needed
if (!dir.exists("06_Figures")) {
  dir.create("06_Figures")
}

# Function to create horizontal bar charts



# Chart 1: General health


# Check measurement units
unique(raw_data$unit)

# Check reference year
unique(raw_data$TIME_PERIOD)

# Check quality flags
table(raw_data$OBS_FLAG, useNA = "always")

# STEP 70: Inspect flagged observations

flagged_data <- subset(
  raw_data,
  OBS_FLAG %in% c("b", "u")
)

flagged_data[, c(
  "geo",
  "ind_type",
  "indic_is",
  "TIME_PERIOD",
  "OBS_VALUE",
  "OBS_FLAG"
)]
# STEP 71: Display flagged data clearly

options(width = 200)

print(
  flagged_data[, c(
    "geo",
    "indic_is",
    "OBS_VALUE",
    "OBS_FLAG"
  )],
  row.names = FALSE
)
# STEP 72: Quality assessment by indicator

library(dplyr)

quality_summary <- raw_data %>%
  group_by(indic_is) %>%
  summarise(
    Total = n(),
    Missing = sum(is.na(OBS_VALUE)),
    Break_b = sum(OBS_FLAG == "b", na.rm = TRUE),
    Low_reliability_u = sum(OBS_FLAG == "u", na.rm = TRUE),
    Available = sum(!is.na(OBS_VALUE)),
    .groups = "drop"
  )

print(quality_summary)
# STEP 73: Quality assessment of selected dataset

quality_selected <- country_data %>%
  group_by(indic_is) %>%
  summarise(
    Total = n(),
    Missing = sum(is.na(OBS_VALUE)),
    Break_b = sum(OBS_FLAG == "b", na.rm = TRUE),
    Low_reliability_u = sum(OBS_FLAG == "u", na.rm = TRUE),
    Available = sum(!is.na(OBS_VALUE)),
    .groups = "drop"
  )

print(quality_selected)# STEP 74: Identify flagged observation

flagged_selected <- country_data %>%
  filter(OBS_FLAG == "b") %>%
  select(
    geo,
    indic_is,
    TIME_PERIOD,
    OBS_VALUE,
    OBS_FLAG
  )

print(flagged_selected)# STEP 75: Sensitivity analysis

# Original results
original_results <- country_data %>%
  group_by(indic_is) %>%
  summarise(
    N_original = sum(!is.na(OBS_VALUE)),
    Mean_original = mean(OBS_VALUE, na.rm = TRUE),
    SD_original = sd(OBS_VALUE, na.rm = TRUE),
    .groups = "drop"
  )

# Exclude Czechia only from the flagged indicator
sensitivity_data <- country_data %>%
  filter(
    !(geo == "Czechia" &
        indic_is == "Internet use: seeking health information")
  )

# Recalculate results
sensitivity_results <- sensitivity_data %>%
  group_by(indic_is) %>%
  summarise(
    N_sensitivity = sum(!is.na(OBS_VALUE)),
    Mean_sensitivity = mean(OBS_VALUE, na.rm = TRUE),
    SD_sensitivity = sd(OBS_VALUE, na.rm = TRUE),
    .groups = "drop"
  )

# Compare both analyses
sensitivity_comparison <- left_join(
  original_results,
  sensitivity_results,
  by = "indic_is"
)

print(sensitivity_comparison)# STEP 76: Final descriptive results table

final_results <- country_data %>%
  group_by(indic_is) %>%
  summarise(
    N = sum(!is.na(OBS_VALUE)),
    Mean = round(mean(OBS_VALUE, na.rm = TRUE), 2),
    SD = round(sd(OBS_VALUE, na.rm = TRUE), 2),
    Median = round(median(OBS_VALUE, na.rm = TRUE), 2),
    Minimum = round(min(OBS_VALUE, na.rm = TRUE), 2),
    Maximum = round(max(OBS_VALUE, na.rm = TRUE), 2),
    .groups = "drop"
  )

print(final_results)# STEP 77: Export final descriptive results

write.csv(
  final_results,
  "07_Tables/final_descriptive_results.csv",
  row.names = FALSE
)

# Confirm file was saved
file.exists("07_Tables/final_descriptive_results.csv")