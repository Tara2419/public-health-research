
# STEP 96: Subgroup data quality assessment

library(dplyr)

raw_data <- read.csv(
  "03_Data/eurostat_2025_clean.csv"
)

subgroup_data <- raw_data %>%
  filter(
    TIME_PERIOD == 2025,
    geo %in% country_data$geo,
    ind_type != "All individuals"
  )

subgroup_quality <- subgroup_data %>%
  group_by(ind_type, indic_is) %>%
  summarise(
    Countries = n_distinct(geo),
    Available = sum(!is.na(OBS_VALUE)),
    Missing = sum(is.na(OBS_VALUE)),
    Low_reliability = sum(OBS_FLAG == "u", na.rm = TRUE),
    Break_in_series = sum(OBS_FLAG == "b", na.rm = TRUE),
    .groups = "drop"
  )

View(subgroup_quality)

# STEP 103: Descriptive analysis of population inequalities

subgroup_summary <- subgroup_data %>%
  group_by(indic_is, ind_type) %>%
  summarise(
    N_countries = sum(!is.na(OBS_VALUE)),
    Mean_percent = mean(OBS_VALUE, na.rm = TRUE),
    Median_percent = median(OBS_VALUE, na.rm = TRUE),
    SD = sd(OBS_VALUE, na.rm = TRUE),
    Minimum = min(OBS_VALUE, na.rm = TRUE),
    Maximum = max(OBS_VALUE, na.rm = TRUE),
    Low_reliability = sum(OBS_FLAG == "u", na.rm = TRUE),
    Break_in_series = sum(OBS_FLAG == "b", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(indic_is, ind_type)

View(subgroup_summary)

# STEP 104: Gender inequality analysis

female_data <- subgroup_data %>%
  filter(ind_type == "Females, 16 to 74 years old") %>%
  select(geo, indic_is, Female = OBS_VALUE)

male_data <- subgroup_data %>%
  filter(ind_type == "Males, 16 to 74 years old") %>%
  select(geo, indic_is, Male = OBS_VALUE)

gender_data <- inner_join(
  female_data,
  male_data,
  by = c("geo", "indic_is")
) %>%
  mutate(
    Gender_gap = Female - Male
  )

stopifnot(
  nrow(gender_data) == 81,
  !anyDuplicated(gender_data[c("geo", "indic_is")]),
  !anyNA(gender_data$Gender_gap)
)

View(gender_data)

# STEP 105: Statistical tests for gender differences

gender_tests <- gender_data %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    d <- .x$Gender_gap
    
    tibble(
      N = length(d),
      Mean_gap = mean(d),
      SD_gap = sd(d),
      Median_gap = median(d),
      Positive_countries = sum(d > 0),
      Negative_countries = sum(d < 0),
      Shapiro_p = shapiro.test(d)$p.value,
      Paired_t_p = t.test(
        .x$Female,
        .x$Male,
        paired = TRUE
      )$p.value,
      Wilcoxon_p = wilcox.test(
        .x$Female,
        .x$Male,
        paired = TRUE,
        exact = FALSE
      )$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    Wilcoxon_adjusted_p = p.adjust(
      Wilcoxon_p,
      method = "BH"
    )
  )

View(gender_tests)

# STEP 106: Sensitivity analysis excluding Czechia

gender_sensitivity <- gender_data %>%
  filter(
    !(
      indic_is == "Internet use: seeking health information" &
        geo == "Czechia"
    )
  ) %>%
  group_by(indic_is) %>%
  summarise(
    N = n(),
    Mean_gap = mean(Gender_gap),
    Median_gap = median(Gender_gap),
    Paired_t_p = t.test(
      Female, Male, paired = TRUE
    )$p.value,
    Wilcoxon_p = wilcox.test(
      Female, Male,
      paired = TRUE,
      exact = FALSE
    )$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    Adjusted_p = p.adjust(Wilcoxon_p, method = "BH")
  )

View(gender_sensitivity)

# STEP 106: Sensitivity analysis excluding Czechia

gender_sensitivity <- gender_data %>%
  filter(
    !(
      indic_is == "Internet use: seeking health information" &
        geo == "Czechia"
    )
  ) %>%
  group_by(indic_is) %>%
  summarise(
    N = n(),
    Mean_gap = mean(Gender_gap),
    Median_gap = median(Gender_gap),
    Paired_t_p = t.test(
      Female, Male, paired = TRUE
    )$p.value,
    Wilcoxon_p = wilcox.test(
      Female, Male,
      paired = TRUE,
      exact = FALSE
    )$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    Adjusted_p = p.adjust(Wilcoxon_p, method = "BH")
  )

View(gender_sensitivity)

# STEP 107: Educational inequality analysis

education_wide <- subgroup_data %>%
  filter(
    ind_type %in% c(
      "Individuals with high formal education",
      "Individuals with medium formal education",
      "Individuals with no or low formal education"
    )
  ) %>%
  select(geo, indic_is, ind_type, OBS_VALUE) %>%
  tidyr::pivot_wider(
    names_from = ind_type,
    values_from = OBS_VALUE
  ) %>%
  rename(
    High = `Individuals with high formal education`,
    Medium = `Individuals with medium formal education`,
    Low = `Individuals with no or low formal education`
  ) %>%
  arrange(indic_is, geo)

stopifnot(
  nrow(education_wide) == 81,
  !anyNA(education_wide)
)

education_tests <- education_wide %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    test <- friedman.test(
      as.matrix(
        .x[, c("High", "Medium", "Low")]
      )
    )
    
    tibble(
      N = nrow(.x),
      Mean_High = mean(.x$High),
      Mean_Medium = mean(.x$Medium),
      Mean_Low = mean(.x$Low),
      Friedman_chisq = unname(test$statistic),
      df = unname(test$parameter),
      p_value = test$p.value,
      Kendall_W = unname(test$statistic) /
        (nrow(.x) * 2)
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(p_value, method = "BH")
  )

View(education_tests)

# STEP 108: Pairwise post-hoc education comparisons

education_posthoc <- education_wide %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    tests <- list(
      "High vs Medium" = wilcox.test(
        .x$High, .x$Medium,
        paired = TRUE, exact = FALSE
      ),
      "High vs Low" = wilcox.test(
        .x$High, .x$Low,
        paired = TRUE, exact = FALSE
      ),
      "Medium vs Low" = wilcox.test(
        .x$Medium, .x$Low,
        paired = TRUE, exact = FALSE
      )
    )
    
    tibble(
      Comparison = names(tests),
      W = vapply(
        tests,
        function(x) unname(x$statistic),
        numeric(1)
      ),
      p_value = vapply(
        tests,
        function(x) x$p.value,
        numeric(1)
      )
    )
  }) %>%
  ungroup() %>%
  group_by(indic_is) %>%
  mutate(
    Adjusted_p_within_indicator = p.adjust(
      p_value, method = "BH"
    )
  ) %>%
  ungroup() %>%
  mutate(
    Adjusted_p_all_9 = p.adjust(
      p_value, method = "BH"
    )
  )

View(education_posthoc)

# STEP 109: Educational inequality effect sizes

education_effects <- education_wide %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    comparisons <- list(
      "High vs Medium" = .x$High - .x$Medium,
      "High vs Low" = .x$High - .x$Low,
      "Medium vs Low" = .x$Medium - .x$Low
    )
    
    bind_rows(lapply(names(comparisons), function(nm) {
      
      d <- comparisons[[nm]]
      nonzero <- d[d != 0]
      ranks <- rank(abs(nonzero))
      
      positive_ranks <- sum(ranks[nonzero > 0])
      negative_ranks <- sum(ranks[nonzero < 0])
      
      tibble(
        Comparison = nm,
        N = length(d),
        Mean_difference = mean(d),
        Median_difference = median(d),
        SD_difference = sd(d),
        Positive_countries = sum(d > 0),
        Negative_countries = sum(d < 0),
        Rank_biserial = ifelse(
          length(nonzero) > 0,
          (positive_ranks - negative_ranks) /
            (positive_ranks + negative_ranks),
          NA_real_
        )
      )
    }))
  }) %>%
  ungroup()

View(education_effects)

# STEP 110: Education sensitivity analysis

education_sensitivity <- education_wide %>%
  filter(
    !(
      indic_is == "Internet use: seeking health information" &
        geo == "Czechia"
    )
  ) %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    test <- friedman.test(
      as.matrix(.x[, c("High", "Medium", "Low")])
    )
    
    tibble(
      N = nrow(.x),
      Mean_High = mean(.x$High),
      Mean_Medium = mean(.x$Medium),
      Mean_Low = mean(.x$Low),
      Friedman_chisq = unname(test$statistic),
      p_value = test$p.value,
      Kendall_W = unname(test$statistic) /
        (nrow(.x) * 2)
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(p_value, method = "BH")
  )

View(education_sensitivity)

# STEP 111: Age inequality analysis

age_levels <- c(
  "Individuals, 16 to 24 years old",
  "Individuals, 25 to 34 years old",
  "Individuals, 35 to 44 years old",
  "Individuals, 45 to 54 years old",
  "Individuals, 55 to 64 years old",
  "Individuals, 65 to 74 years old"
)

age_wide <- subgroup_data %>%
  filter(ind_type %in% age_levels) %>%
  select(geo, indic_is, ind_type, OBS_VALUE) %>%
  tidyr::pivot_wider(
    names_from = ind_type,
    values_from = OBS_VALUE
  ) %>%
  arrange(indic_is, geo)

stopifnot(
  nrow(age_wide) == 81,
  !anyNA(as.matrix(age_wide[, age_levels]))
)

age_tests <- age_wide %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    age_matrix <- as.matrix(.x[, age_levels])
    
    test <- friedman.test(age_matrix)
    
    tibble(
      N_countries = nrow(.x),
      Mean_16_24 = mean(.x[[age_levels[1]]]),
      Mean_25_34 = mean(.x[[age_levels[2]]]),
      Mean_35_44 = mean(.x[[age_levels[3]]]),
      Mean_45_54 = mean(.x[[age_levels[4]]]),
      Mean_55_64 = mean(.x[[age_levels[5]]]),
      Mean_65_74 = mean(.x[[age_levels[6]]]),
      Friedman_chisq = unname(test$statistic),
      df = unname(test$parameter),
      p_value = test$p.value,
      Kendall_W = unname(test$statistic) /
        (nrow(.x) * 5)
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(p_value, method = "BH")
  )

View(age_tests)

# STEP 112: Pairwise post-hoc age comparisons

age_pairs <- combn(age_levels, 2, simplify = FALSE)

age_posthoc <- age_wide %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    bind_rows(lapply(age_pairs, function(pair) {
      
      x <- .x[[pair[1]]]
      y <- .x[[pair[2]]]
      
      test <- wilcox.test(
        x, y,
        paired = TRUE,
        exact = FALSE
      )
      
      tibble(
        Comparison = paste(
          sub("Individuals, ", "", pair[1]),
          "vs",
          sub("Individuals, ", "", pair[2])
        ),
        Mean_difference = mean(x - y),
        Median_difference = median(x - y),
        Positive_countries = sum(x > y),
        Negative_countries = sum(x < y),
        Wilcoxon_p = test$p.value
      )
    }))
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p_all_45 = p.adjust(
      Wilcoxon_p,
      method = "BH"
    )
  ) %>%
  arrange(indic_is, Adjusted_p_all_45)

View(age_posthoc)

# STEP 113: Age sensitivity analysis

age_sensitivity <- age_wide %>%
  filter(
    !(
      indic_is == "Internet use: seeking health information" &
        geo == "Czechia"
    )
  ) %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    age_matrix <- as.matrix(.x[, age_levels])
    
    test <- friedman.test(age_matrix)
    
    tibble(
      N = nrow(.x),
      Mean_16_24 = mean(.x[[age_levels[1]]]),
      Mean_25_34 = mean(.x[[age_levels[2]]]),
      Mean_35_44 = mean(.x[[age_levels[3]]]),
      Mean_45_54 = mean(.x[[age_levels[4]]]),
      Mean_55_64 = mean(.x[[age_levels[5]]]),
      Mean_65_74 = mean(.x[[age_levels[6]]]),
      Friedman_chisq = unname(test$statistic),
      p_value = test$p.value,
      Kendall_W = unname(test$statistic) /
        (nrow(.x) * 5)
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(p_value, method = "BH")
  )

View(age_sensitivity)

# STEP 114: Employment inequality analysis

employed_data <- subgroup_data %>%
  filter(
    ind_type == "Employees, self-employed, family workers"
  ) %>%
  select(
    geo,
    indic_is,
    Employed = OBS_VALUE
  )

unemployed_data <- subgroup_data %>%
  filter(
    ind_type == "Unemployed"
  ) %>%
  select(
    geo,
    indic_is,
    Unemployed = OBS_VALUE
  )

employment_data <- inner_join(
  employed_data,
  unemployed_data,
  by = c("geo", "indic_is")
) %>%
  mutate(
    Employment_gap = Employed - Unemployed
  ) %>%
  arrange(indic_is, geo)

stopifnot(
  nrow(employment_data) == 79,
  !anyDuplicated(
    employment_data[c("geo", "indic_is")]
  ),
  !anyNA(employment_data$Employment_gap)
)

View(employment_data)

# STEP 115: Statistical tests for employment inequality

employment_tests <- employment_data %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    d <- .x$Employment_gap
    
    tibble(
      N = length(d),
      Mean_gap = mean(d),
      SD_gap = sd(d),
      Median_gap = median(d),
      Positive_countries = sum(d > 0),
      Negative_countries = sum(d < 0),
      Shapiro_p = shapiro.test(d)$p.value,
      Paired_t_p = t.test(
        .x$Employed,
        .x$Unemployed,
        paired = TRUE
      )$p.value,
      Wilcoxon_p = wilcox.test(
        .x$Employed,
        .x$Unemployed,
        paired = TRUE,
        exact = FALSE
      )$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(
      Wilcoxon_p,
      method = "BH"
    )
  )

View(employment_tests)

# STEP 116: Employment sensitivity analysis
# Excluding observations flagged as low reliability (u)

employed_flagged <- subgroup_data %>%
  filter(
    ind_type == "Employees, self-employed, family workers"
  ) %>%
  select(
    geo, indic_is,
    Employed = OBS_VALUE,
    Employed_flag = OBS_FLAG
  )

unemployed_flagged <- subgroup_data %>%
  filter(
    ind_type == "Unemployed"
  ) %>%
  select(
    geo, indic_is,
    Unemployed = OBS_VALUE,
    Unemployed_flag = OBS_FLAG
  )

employment_sensitivity_data <- inner_join(
  employed_flagged,
  unemployed_flagged,
  by = c("geo", "indic_is")
) %>%
  filter(
    is.na(Employed_flag) | Employed_flag != "u",
    is.na(Unemployed_flag) | Unemployed_flag != "u"
  ) %>%
  mutate(
    Employment_gap = Employed - Unemployed
  )

employment_sensitivity <- employment_sensitivity_data %>%
  group_by(indic_is) %>%
  group_modify(~ {
    
    d <- .x$Employment_gap
    
    tibble(
      N = length(d),
      Mean_gap = mean(d),
      Median_gap = median(d),
      Positive_countries = sum(d > 0),
      Negative_countries = sum(d < 0),
      Paired_t_p = t.test(
        .x$Employed,
        .x$Unemployed,
        paired = TRUE
      )$p.value,
      Wilcoxon_p = wilcox.test(
        .x$Employed,
        .x$Unemployed,
        paired = TRUE,
        exact = FALSE
      )$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    Adjusted_p = p.adjust(
      Wilcoxon_p,
      method = "BH"
    )
  )

View(employment_sensitivity)

# STEP 117: Integrated statistical results

results_overview <- bind_rows(
  
  gender_tests %>%
    transmute(
      Indicator = indic_is,
      Domain = "Gender",
      N,
      Test = "Wilcoxon signed-rank",
      Statistic = NA_real_,
      P_value = Wilcoxon_p,
      Adjusted_p = Wilcoxon_adjusted_p,
      Effect_size = NA_real_
    ),
  
  education_tests %>%
    transmute(
      Indicator = indic_is,
      Domain = "Education",
      N,
      Test = "Friedman",
      Statistic = Friedman_chisq,
      P_value = p_value,
      Adjusted_p,
      Effect_size = Kendall_W
    ),
  
  age_tests %>%
    transmute(
      Indicator = indic_is,
      Domain = "Age",
      N = N_countries,
      Test = "Friedman",
      Statistic = Friedman_chisq,
      P_value = p_value,
      Adjusted_p,
      Effect_size = Kendall_W
    ),
  
  employment_tests %>%
    transmute(
      Indicator = indic_is,
      Domain = "Employment",
      N,
      Test = "Wilcoxon signed-rank",
      Statistic = NA_real_,
      P_value = Wilcoxon_p,
      Adjusted_p,
      Effect_size = NA_real_
    )
)

View(results_overview)

write.csv(
  results_overview,
  "Results_Overview.csv",
  row.names = FALSE
)

# STEP 118: Calculate paired effect sizes

paired_effects <- bind_rows(
  
  gender_data %>%
    transmute(
      Domain = "Gender",
      Indicator = indic_is,
      Gap = Gender_gap
    ),
  
  employment_data %>%
    transmute(
      Domain = "Employment",
      Indicator = indic_is,
      Gap = Employment_gap
    )
  
) %>%
  group_by(Domain, Indicator) %>%
  group_modify(~ {
    
    d <- .x$Gap
    d_nonzero <- d[d != 0]
    
    ranks <- rank(abs(d_nonzero))
    
    W_positive <- sum(ranks[d_nonzero > 0])
    W_negative <- sum(ranks[d_nonzero < 0])
    
    tibble(
      N = length(d),
      Mean_difference = mean(d),
      Wilcoxon_W = W_positive,
      Rank_biserial = ifelse(
        sum(ranks) > 0,
        (W_positive - W_negative) / sum(ranks),
        NA_real_
      )
    )
  }) %>%
  ungroup()


# STEP 118: Final effect size calculation

paired_effects <- bind_rows(
  gender_data %>%
    transmute(
      Domain = "Gender",
      Indicator = indic_is,
      Gap = Gender_gap
    ),
  employment_data %>%
    transmute(
      Domain = "Employment",
      Indicator = indic_is,
      Gap = Employment_gap
    )
) %>%
  group_by(Domain, Indicator) %>%
  group_modify(~ {
    
    d <- .x$Gap
    d <- d[!is.na(d)]
    d_nonzero <- d[d != 0]
    
    ranks <- rank(abs(d_nonzero))
    
    W_positive <- sum(ranks[d_nonzero > 0])
    W_negative <- sum(ranks[d_nonzero < 0])
    
    tibble(
      Mean_difference = mean(d),
      Wilcoxon_W = W_positive,
      Rank_biserial =
        (W_positive - W_negative) /
        (W_positive + W_negative)
    )
  }) %>%
  ungroup()

# STEP 118B: Final results table

results_overview_final <- results_overview %>%
  left_join(
    paired_effects,
    by = c("Domain", "Indicator")
  ) %>%
  mutate(
    Statistic = ifelse(
      Test == "Wilcoxon signed-rank",
      Wilcoxon_W,
      Statistic
    ),
    Effect_size = ifelse(
      Test == "Wilcoxon signed-rank",
      Rank_biserial,
      Effect_size
    )
  ) %>%
  select(
    Indicator,
    Domain,
    N,
    Test,
    Statistic,
    P_value,
    Adjusted_p,
    Effect_size,
    Mean_difference
  )

View(results_overview_final)

write.csv(
  results_overview_final,
  "Results_Overview_Final.csv",
  row.names = FALSE
)

# STEP 139: Sensitivity analysis visualization

library(ggplot2)
library(dplyr)

plot_data <- effect_sensitivity_v2 %>%
  mutate(
    Dataset = factor(
      Dataset,
      levels = c(
        "Primary",
        "Without_b",
        "Without_u",
        "Strict"
      ),
      labels = c(
        "Primary",
        "Without b",
        "Without u",
        "Strict"
      )
    )
  )

p_sensitivity <- ggplot(
  plot_data,
  aes(
    x = Dataset,
    y = Effect_size,
    group = Indicator
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.7) +
  facet_wrap(
    vars(Domain, Indicator),
    scales = "free_y",
    ncol = 3,
    labeller = label_wrap_gen(width = 28)
  ) +
  labs(
    title = "Sensitivity Analysis of Effect Sizes",
    subtitle = "Comparison across four analytical datasets",
    x = "Analytical dataset",
    y = "Effect size"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(
      angle = 35,
      hjust = 1
    ),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    panel.spacing = unit(1.2, "lines")
  )

dir.create(
  "08_Figures",
  showWarnings = FALSE,
  recursive = TRUE
)

ggsave(
  "08_Figures/Figure_Sensitivity_EffectSizes.png",
  plot = p_sensitivity,
  width = 14,
  height = 11,
  dpi = 300
)

print(p_sensitivity)

file.exists(
  "08_Figures/Figure_Sensitivity_EffectSizes.png"
)

# STEP 140: Final forest plot

library(ggplot2)
library(dplyr)

forest_data <- bootstrap_master %>%
  mutate(
    Outcome = case_when(
      Indicator == "Internet use: seeking health information" ~ "General health",
      grepl("mental health", Indicator) ~ "Mental health",
      grepl("physical health", Indicator) ~ "Physical health"
    ),
    Outcome = factor(
      Outcome,
      levels = c(
        "Physical health",
        "Mental health",
        "General health"
      )
    ),
    Panel = factor(
      Domain,
      levels = c("Gender", "Education", "Age", "Employment"),
      labels = c(
        "Gender (Rank-biserial)",
        "Education (Kendall's W)",
        "Age (Kendall's W)",
        "Employment (Rank-biserial)"
      )
    )
  )

p_forest <- ggplot(
  forest_data,
  aes(
    x = Effect,
    y = Outcome,
    color = Outcome
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_segment(
    aes(
      x = Effect_CI_low,
      xend = Effect_CI_high,
      yend = Outcome
    ),
    linewidth = 1.1
  ) +
  geom_point(size = 3.8) +
  facet_wrap(~Panel, ncol = 2) +
  scale_color_manual(
    values = c(
      "General health" = "#2878B5",
      "Mental health" = "#8055A5",
      "Physical health" = "#168C87"
    )
  ) +
  scale_x_continuous(
    breaks = seq(-1, 1, 0.5),
    limits = c(-1.05, 1.05)
  ) +
  labs(
    title = "Inequalities in Online Health Information-Seeking",
    subtitle = "EU countries, 2025 | 5,000 bootstrap resamples",
    x = "Effect size and 95% bootstrap interval",
    y = NULL,
    caption = "Source: Eurostat, 2025. Country-level paired analysis."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.spacing = grid::unit(1.5, "lines")
  )

ggsave(
  "06_Figures/Figure_7_Forest_Plot.png",
  p_forest,
  width = 12,
  height = 7,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_7_Forest_Plot.pdf",
  p_forest,
  width = 12,
  height = 7
)

print(p_forest)

file.exists(
  "06_Figures/Figure_7_Forest_Plot.png",
  "06_Figures/Figure_7_Forest_Plot.pdf"
)

# STEP 140: Final primary forest plot

library(ggplot2)
library(dplyr)

forest_data <- bootstrap_primary %>%
  mutate(
    Outcome = case_when(
      grepl("mental health", Indicator) ~ "Mental health",
      grepl("physical health", Indicator) ~ "Physical health",
      TRUE ~ "General health"
    ),
    Domain = factor(
      Domain,
      levels = c("Gender", "Education", "Age", "Employment")
    ),
    Outcome = factor(
      Outcome,
      levels = c(
        "General health",
        "Mental health",
        "Physical health"
      )
    )
  )

dir.create(
  "06_Figures",
  showWarnings = FALSE,
  recursive = TRUE
)

p_forest <- ggplot(
  forest_data,
  aes(
    x = Effect,
    y = Outcome,
    color = Outcome
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_segment(
    aes(
      x = Effect_CI_low,
      xend = Effect_CI_high,
      yend = Outcome
    ),
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  facet_wrap(~Domain, ncol = 2) +
  coord_cartesian(xlim = c(-1.05, 1.05)) +
  labs(
    title = "Inequalities in Online Health Information-Seeking",
    subtitle = "Primary analysis | 95% bootstrap confidence intervals",
    x = "Effect size",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

ggsave(
  "06_Figures/Figure_7_Forest_Plot.png",
  p_forest,
  width = 12,
  height = 8,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_7_Forest_Plot.pdf",
  p_forest,
  width = 12,
  height = 8
)

print(p_forest)

file.exists(c(
  "06_Figures/Figure_7_Forest_Plot.png",
  "06_Figures/Figure_7_Forest_Plot.pdf"
))

# STEP 140: Final Bootstrap Forest Plots

library(ggplot2)
library(dplyr)

# Prepare data
forest_data <- bootstrap_primary %>%
  mutate(
    Outcome = case_when(
      grepl("mental health", Indicator) ~ "Mental health",
      grepl("physical health", Indicator) ~ "Physical health",
      TRUE ~ "General health"
    ),
    Outcome = factor(
      Outcome,
      levels = c(
        "General health",
        "Mental health",
        "Physical health"
      )
    )
  )

dir.create(
  "06_Figures",
  showWarnings = FALSE,
  recursive = TRUE
)

# Reusable plotting function
make_forest <- function(data, title, subtitle, limits) {
  
  ggplot(
    data,
    aes(
      x = Effect,
      y = Outcome,
      color = Outcome
    )
  ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      color = "grey60"
    ) +
    geom_segment(
      aes(
        x = Effect_CI_low,
        xend = Effect_CI_high,
        yend = Outcome
      ),
      linewidth = 1
    ) +
    geom_point(size = 3.5) +
    facet_wrap(~Domain, ncol = 2) +
    coord_cartesian(xlim = limits) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Effect size (95% Bootstrap CI)",
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      strip.text = element_text(face = "bold"),
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

# Figure 1: Rank-biserial correlation

rank_data <- forest_data %>%
  filter(Domain %in% c("Gender", "Employment"))

p_rank <- make_forest(
  rank_data,
  "Gender and Employment Inequalities",
  "Rank-biserial correlation | Primary analysis",
  c(-1.05, 1.05)
)

ggsave(
  "06_Figures/Figure_7_Rank_Biserial.png",
  p_rank,
  width = 11,
  height = 7,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_7_Rank_Biserial.pdf",
  p_rank,
  width = 11,
  height = 7
)

# Figure 2: Kendall's W

kendall_data <- forest_data %>%
  filter(Domain %in% c("Education", "Age"))

p_kendall <- make_forest(
  kendall_data,
  "Educational and Age Inequalities",
  "Kendall's W | Primary analysis",
  c(0, 1.05)
)

ggsave(
  "06_Figures/Figure_8_Kendall_W.png",
  p_kendall,
  width = 11,
  height = 7,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_8_Kendall_W.pdf",
  p_kendall,
  width = 11,
  height = 7
)

# Display figures
print(p_rank)
print(p_kendall)

# Verify saved files
file.exists(c(
  "06_Figures/Figure_7_Rank_Biserial.png",
  "06_Figures/Figure_7_Rank_Biserial.pdf",
  "06_Figures/Figure_8_Kendall_W.png",
  "06_Figures/Figure_8_Kendall_W.pdf"
))

# STEP 140 - FINAL FIGURES
# Using existing bootstrap results

library(ggplot2)
library(dplyr)

# Check required columns
stopifnot(all(c(
  "Domain", "Indicator", "Effect",
  "Effect_CI_low", "Effect_CI_high"
) %in% names(bootstrap_primary)))

# Prepare data
forest_data <- bootstrap_primary %>%
  mutate(
    Outcome = case_when(
      grepl("mental health", Indicator) ~ "Mental health",
      grepl("physical health", Indicator) ~ "Physical health",
      TRUE ~ "General health"
    ),
    Outcome = factor(
      Outcome,
      levels = c(
        "General health",
        "Mental health",
        "Physical health"
      )
    )
  )

# Create output folder
dir.create(
  "06_Figures",
  showWarnings = FALSE,
  recursive = TRUE
)

# FIGURE 7: Rank-biserial correlation
rank_data <- forest_data %>%
  filter(Domain %in% c("Gender", "Employment"))

p_rank <- ggplot(
  rank_data,
  aes(x = Effect, y = Outcome, color = Outcome)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_segment(
    aes(
      x = Effect_CI_low,
      xend = Effect_CI_high,
      yend = Outcome
    ),
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  facet_wrap(~Domain, ncol = 2) +
  coord_cartesian(xlim = c(-1.05, 1.05)) +
  labs(
    title = "Gender and Employment Inequalities",
    subtitle = "Rank-biserial correlation | Primary analysis",
    x = "Effect size (95% Bootstrap CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

# Save Figure 7
ggsave(
  "06_Figures/Figure_7_RankBiserial_Primary.png",
  p_rank,
  width = 11,
  height = 7,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_7_RankBiserial_Primary.pdf",
  p_rank,
  width = 11,
  height = 7
)

# FIGURE 8: Kendall's W
kendall_data <- forest_data %>%
  filter(Domain %in% c("Education", "Age"))

p_kendall <- ggplot(
  kendall_data,
  aes(x = Effect, y = Outcome, color = Outcome)
) +
  geom_segment(
    aes(
      x = Effect_CI_low,
      xend = Effect_CI_high,
      yend = Outcome
    ),
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  facet_wrap(~Domain, ncol = 2) +
  coord_cartesian(xlim = c(0, 1.05)) +
  labs(
    title = "Educational and Age Inequalities",
    subtitle = "Kendall's W | Primary analysis",
    x = "Effect size (95% Bootstrap CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

# Save Figure 8
ggsave(
  "06_Figures/Figure_8_KendallW_Primary.png",
  p_kendall,
  width = 11,
  height = 7,
  dpi = 600
)

ggsave(
  "06_Figures/Figure_8_KendallW_Primary.pdf",
  p_kendall,
  width = 11,
  height = 7
)

# Display figures
print(p_rank)
print(p_kendall)

# Verify files
file.exists(c(
  "06_Figures/Figure_7_RankBiserial_Primary.png",
  "06_Figures/Figure_7_RankBiserial_Primary.pdf",
  "06_Figures/Figure_8_KendallW_Primary.png",
  "06_Figures/Figure_8_KendallW_Primary.pdf"
))
