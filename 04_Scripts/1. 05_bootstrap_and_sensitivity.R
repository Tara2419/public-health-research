
library(dplyr)
library(tidyr)
eu27 <- c(
  "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia",
  "Denmark", "Estonia", "Finland", "France", "Germany", "Greece",
  "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg",
  "Malta", "Netherlands", "Poland", "Portugal", "Romania", "Slovakia",
  "Slovenia", "Spain", "Sweden"
)

domain_groups <- list(
  Gender = c("Females, 16 to 74 years old", "Males, 16 to 74 years old"),
  Education = c(
    "Individuals with high formal education",
    "Individuals with medium formal education",
    "Individuals with no or low formal education"
  ),
  Age = sprintf(
    "Individuals, %d to %d years old",
    c(16, 25, 35, 45, 55, 65),
    c(24, 34, 44, 54, 64, 74)
  ),
  Employment = c("Employees, self-employed, family workers", "Unemployed")
)

analysis_main <- read.csv("03_Data/eurostat_2025_clean.csv") |>
  filter(geo %in% eu27) |>
  mutate(OBS_FLAG_clean = trimws(coalesce(as.character(OBS_FLAG), "")))
indicators <- c(
  "Internet use: seeking health information",
  "Internet use: seeking information on mental health",
  "Internet use: seeking information on physical health"
)

analysis_2025 <- analysis_main |>
  filter(
    TIME_PERIOD == 2025,
    unit == "Percentage of individuals",
    indic_is %in% indicators,
    ind_type %in% unlist(domain_groups, use.names = FALSE),
    is.finite(OBS_VALUE)
  )

stopifnot(
  n_distinct(analysis_2025$geo) == 27L,
  !anyDuplicated(analysis_2025[c("geo", "indic_is", "ind_type")])
)

flags <- tolower(coalesce(as.character(analysis_2025$OBS_FLAG_clean), ""))
has_b <- grepl("b", flags, fixed = TRUE)
has_u <- grepl("u", flags, fixed = TRUE)

scenarios <- list(
  Primary = analysis_2025,
  Without_b = analysis_2025[!has_b, ],
  Without_u = analysis_2025[!has_u, ],
  Strict = analysis_2025[!has_b & !has_u, ]
)

rank_biserial <- function(gaps) {
  nonzero <- gaps[gaps != 0]
  if (!length(nonzero)) return(NA_real_)
  ranks <- rank(abs(nonzero), ties.method = "average")
  sum(sign(nonzero) * ranks) / sum(ranks)
}

kendall_w <- function(ranks) {
  n <- nrow(ranks)
  midpoint <- (ncol(ranks) + 1) / 2
  denominator <- n * sum((ranks - midpoint)^2)
  if (denominator == 0) return(NA_real_)
  sum((colSums(ranks) - n * midpoint)^2) / denominator
}

run_comparison <- function(dat, scenario, domain, indicator, iterations = 0L) {
  groups <- domain_groups[[domain]]
  
  wide <- dat |>
    filter(indic_is == indicator, ind_type %in% groups) |>
    select(geo, ind_type, OBS_VALUE) |>
    pivot_wider(names_from = ind_type, values_from = OBS_VALUE) |>
    drop_na(all_of(groups))
  
  n <- nrow(wide)
  stopifnot(n >= 3L)
  
  if (domain %in% c("Gender", "Employment")) {
    gaps <- wide[[groups[1]]] - wide[[groups[2]]]
    test <- wilcox.test(
      wide[[groups[1]]], wide[[groups[2]]], paired = TRUE, exact = FALSE
    )
    calculate <- function(rows) {
      c(effect = rank_biserial(gaps[rows]), gap = median(gaps[rows]))
    }
  } else {
    values <- as.matrix(wide[, groups, drop = FALSE])
    test <- friedman.test(values)
    ranks <- t(apply(values, 1, rank, ties.method = "average"))
    calculate <- function(rows) {
      c(effect = kendall_w(ranks[rows, , drop = FALSE]), gap = NA_real_)
    }
  }
  
  observed <- calculate(seq_len(n))
  result <- tibble(
    Dataset = scenario, Domain = domain, Indicator = indicator,
    N = n, Statistic = unname(test$statistic), p_value = test$p.value,
    Effect_size = observed[["effect"]], Median_difference = observed[["gap"]]
  )
  
  if (iterations > 0L) {
    draws <- replicate(iterations, calculate(sample.int(n, n, replace = TRUE)))
    effect_ci <- quantile(draws["effect", ], c(.025, .975), na.rm = TRUE)
    gap_ci <- quantile(draws["gap", ], c(.025, .975), na.rm = TRUE)
    result$Effect_CI_low <- unname(effect_ci[1])
    result$Effect_CI_high <- unname(effect_ci[2])
    result$Median_CI_low <- unname(gap_ci[1])
    result$Median_CI_high <- unname(gap_ci[2])
  }
  
  result
}

run_scenario <- function(scenario, iterations = 0L) {
  bind_rows(lapply(names(domain_groups), function(domain) {
    bind_rows(lapply(indicators, function(indicator) {
      run_comparison(scenarios[[scenario]], scenario, domain, indicator, iterations)
    }))
  })) |>
    mutate(p_adjusted_BH = p.adjust(p_value, method = "BH"))
}

sensitivity_check <- bind_rows(lapply(names(scenarios), run_scenario))
stopifnot(nrow(sensitivity_check) == 48L)

# Compare the reconstructed results with the existing sensitivity table.
reference_columns <- c(
  "Dataset", "Domain", "Indicator", "N", "Statistic", "p_value",
  "Effect_size", "Median_difference", "p_adjusted_BH"
)
ordered_results <- function(x) {
  x |>
    select(all_of(reference_columns)) |>
    mutate(across(c(Dataset, Domain, Indicator), as.character)) |>
    arrange(Dataset, Domain, Indicator) |>
    as.data.frame()
}
s1_reference <- read.csv(
  "09_Supplementary/Table_S1_Sensitivity_Analyses.csv"
)

print(all.equal(
  ordered_results(sensitivity_check),
  ordered_results(s1_reference),
  tolerance = 1e-8
))

set.seed(2026)
bootstrap_check <- run_scenario("Primary", iterations = 5000L)
dir.create("07_Tables", showWarnings = FALSE)
write.csv(
  bootstrap_check,
  "07_Tables/Bootstrap_Final_2025.csv",
  row.names = FALSE,
  na = ""
)

# Recreate manuscript Figures 5–7 from the final bootstrap results
library(ggplot2)

effect_data <- read.csv("07_Tables/Bootstrap_Final_2025.csv")

health_labels <- c(
  "Internet use: seeking health information" = "General health",
  "Internet use: seeking information on mental health" = "Mental health",
  "Internet use: seeking information on physical health" = "Physical health"
)

effect_data$Health <- factor(
  unname(health_labels[effect_data$Indicator]),
  levels = c("General health", "Mental health", "Physical health")
)
stopifnot(nrow(effect_data) == 12L, !anyNA(effect_data$Health))

employment <- subset(effect_data, Domain == "Employment")
employment$Health <- factor(
  employment$Health,
  levels = c("Physical health", "Mental health", "General health")
)

p5 <- ggplot(employment, aes(y = Health)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_segment(
    aes(x = Median_CI_low, xend = Median_CI_high, yend = Health),
    linewidth = 0.8, colour = "#245B83"
  ) +
  geom_point(aes(x = Median_difference), size = 3, colour = "#245B83") +
  labs(
    x = "Median difference (employed minus unemployed, percentage points)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())

plot_effects <- function(data, axis_label, axis_limits) {
  ggplot(data, aes(y = Health, colour = Health)) +
    geom_segment(
      aes(x = Effect_CI_low, xend = Effect_CI_high, yend = Health),
      linewidth = 0.8
    ) +
    geom_point(aes(x = Effect_size), size = 3) +
    facet_wrap(vars(Domain), nrow = 1) +
    coord_cartesian(xlim = axis_limits) +
    labs(x = axis_label, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none", strip.text = element_text(face = "bold"))
}

p6 <- plot_effects(
  subset(effect_data, Domain %in% c("Employment", "Gender")),
  "Matched-pairs rank-biserial correlation (95% bootstrap CI)",
  c(-1, 1)
) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50")

p7 <- plot_effects(
  subset(effect_data, Domain %in% c("Age", "Education")),
  "Kendall’s W (95% bootstrap CI)",
  c(0, 1)
)

dir.create("06_Figures", showWarnings = FALSE)

ggsave("06_Figures/Figure_5_Employment_Differences_Final.png",
       plot = p5, width = 8, height = 4, dpi = 300)
ggsave("06_Figures/Figure_6_Gender_Employment_Final.png",
       plot = p6, width = 9, height = 4, dpi = 300)
ggsave("06_Figures/Figure_7_Education_Age_Final.png",
       plot = p7, width = 9, height = 4, dpi = 300)

dir.create("07_Tables", showWarnings = FALSE)