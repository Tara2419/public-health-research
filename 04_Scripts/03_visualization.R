
# STEP 82: European geographic boundaries

library(ggplot2)
library(sf)
library(giscoR)
library(viridis)
library(dplyr)

# Download official geographic boundaries
europe_map <- gisco_get_countries(
  year = "2024",
  resolution = "20",
  epsg = "4326",
  region = "all"
)

# Inspect geographic data
print(head(europe_map))
# STEP 83: Select EU-27 countries

eu_map <- europe_map %>%
  filter(EU_STAT == "T")

# Check number of countries
print(nrow(eu_map))

# Check country names
print(sort(eu_map$NAME_ENGL))
# STEP 85: Validate country matching

country_data <- read.csv(
  "03_Data/eurostat_2025_clean.csv"
) %>%
  filter(
    ind_type == "All individuals",
    TIME_PERIOD == 2025,
    geo %in% eu_map$NAME_ENGL
  )

print(setdiff(eu_map$NAME_ENGL, country_data$geo))

print(length(unique(country_data$geo)))

print(table(country_data$indic_is))
# STEP 86: Merge health data with geographic boundaries

mental_data <- country_data %>%
  filter(
    indic_is == "Internet use: seeking information on mental health"
  ) %>%
  select(geo, OBS_VALUE)

physical_data <- country_data %>%
  filter(
    indic_is == "Internet use: seeking information on physical health"
  ) %>%
  select(geo, OBS_VALUE)

mental_map <- left_join(
  eu_map,
  mental_data,
  by = c("NAME_ENGL" = "geo")
)

physical_map <- left_join(
  eu_map,
  physical_data,
  by = c("NAME_ENGL" = "geo")
)

stopifnot(
  nrow(mental_map) == 27,
  nrow(physical_map) == 27
)

print(sum(is.na(mental_map$OBS_VALUE)))
print(sum(is.na(physical_map$OBS_VALUE)))

# STEP 87: Comparative choropleth maps

mental_plot <- ggplot(mental_map) +
  geom_sf(aes(fill = OBS_VALUE),
          color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    limits = c(0, 100),
    name = "Percentage (%)"
  ) +
  coord_sf(
    xlim = c(-12, 35),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  labs(title = "Mental Health Information") +
  theme_void()

physical_plot <- ggplot(physical_map) +
  geom_sf(aes(fill = OBS_VALUE),
          color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    limits = c(0, 100),
    name = "Percentage (%)"
  ) +
  coord_sf(
    xlim = c(-12, 35),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  labs(title = "Physical Health Information") +
  theme_void()

combined_map <- gridExtra::arrangeGrob(
  mental_plot,
  physical_plot,
  ncol = 2,
  top = "Online Health Information-Seeking in the EU, 2025",
  bottom = "Source: Eurostat 2025; geographic boundaries: GISCO 2024"
)

graphics.off()
grid::grid.newpage()
grid::grid.draw(combined_map)

# STEP 88: Improve and export comparative maps

map_data <- bind_rows(
  mental_map %>%
    mutate(Health_Type = "A. Mental health"),
  physical_map %>%
    mutate(Health_Type = "B. Physical health")
)

final_map <- ggplot(map_data) +
  geom_sf(
    aes(fill = OBS_VALUE),
    color = "white",
    linewidth = 0.25
  ) +
  facet_wrap(~Health_Type, ncol = 2) +
  scale_fill_viridis_c(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    name = "Percentage (%)"
  ) +
  coord_sf(
    xlim = c(-12, 35),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  labs(
    title = "Online Health Information-Seeking",
    subtitle = "EU-27 countries, 2025",
    caption = "Source: Eurostat (2025); GISCO (2024)"
  ) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 17, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 12, hjust = 0.5
    ),
    strip.text = element_text(
      size = 13, face = "bold"
    ),
    plot.caption = element_text(
      size = 10, hjust = 0
    ),
    plot.margin = margin(15, 15, 15, 15)
  )

print(final_map)

ggsave(
  "06_Figures/Figure_4_EU_Health_Map.png",
  plot = final_map,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  "06_Figures/Figure_4_EU_Health_Map.pdf",
  plot = final_map,
  width = 12,
  height = 8,
  bg = "white"
)
# STEP 90: Heatmap of health indicators

heatmap_data <- country_data %>%
  mutate(
    Health_Type = case_when(
      indic_is == "Internet use: seeking health information" ~ "General",
      indic_is == "Internet use: seeking information on mental health" ~ "Mental",
      indic_is == "Internet use: seeking information on physical health" ~ "Physical"
    ),
    Health_Type = factor(
      Health_Type,
      levels = c("General", "Mental", "Physical")
    )
  )

health_heatmap <- ggplot(
  heatmap_data,
  aes(x = Health_Type, y = geo, fill = OBS_VALUE)
) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(
    aes(
      label = sprintf("%.1f", OBS_VALUE),
      color = OBS_VALUE >= 50
    ),
    size = 3.2
  ) +
  scale_color_manual(
    values = c("FALSE" = "white", "TRUE" = "black"),
    guide = "none"
  ) +
  scale_fill_viridis_c(
    limits = c(0, 100),
    name = "Percentage (%)"
  ) +
  labs(
    title = "Online Health Information-Seeking",
    subtitle = "Comparison across EU-27 countries, 2025",
    x = "Health information type",
    y = NULL,
    caption = "Source: Eurostat (2025)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(health_heatmap)
# STEP 91: Improve and export heatmap

health_heatmap <- health_heatmap +
  scale_y_discrete(limits = rev(sort(unique(heatmap_data$geo)))) +
  theme(
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 12),
    plot.title = element_text(size = 16, face = "bold"),
    plot.margin = margin(15, 20, 15, 20)
  )

print(health_heatmap)

ggsave(
  "06_Figures/Figure_5_Health_Heatmap.png",
  plot = health_heatmap,
  width = 8,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggsave(
  "06_Figures/Figure_5_Health_Heatmap.pdf",
  plot = health_heatmap,
  width = 8,
  height = 12,
  bg = "white"
)

# STEP 92: Mental vs physical health information gap

gap_data <- inner_join(
  mental_data,
  physical_data,
  by = "geo",
  suffix = c("_Mental", "_Physical")
) %>%
  mutate(
    Gap = OBS_VALUE_Physical - OBS_VALUE_Mental
  )

stopifnot(
  nrow(gap_data) == 27,
  !anyDuplicated(gap_data$geo),
  !anyNA(gap_data$Gap)
)

dumbbell_plot <- ggplot(
  gap_data,
  aes(y = reorder(geo, Gap))
) +
  geom_segment(
    aes(
      x = OBS_VALUE_Mental,
      xend = OBS_VALUE_Physical,
      yend = reorder(geo, Gap)
    ),
    color = "grey70",
    linewidth = 1
  ) +
  geom_point(
    aes(x = OBS_VALUE_Mental,
        color = "Mental health"),
    size = 3.5
  ) +
  geom_point(
    aes(x = OBS_VALUE_Physical,
        color = "Physical health"),
    size = 3.5
  ) +
  scale_color_manual(
    values = c(
      "Mental health" = "#8B78B8",
      "Physical health" = "#399B8B"
    ),
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  labs(
    title = "Mental and Physical Health Information-Seeking",
    subtitle = "Cross-country differences in the EU-27, 2025",
    x = "Percentage of individuals (%)",
    y = NULL,
    caption = "Source: Eurostat (2025)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

print(dumbbell_plot)

# STEP 93: Export dumbbell plot

dumbbell_plot <- dumbbell_plot +
  theme(
    axis.text.y = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold"),
    plot.margin = margin(20, 20, 20, 20)
  )

print(dumbbell_plot)

ggsave(
  "06_Figures/Figure_6_Health_Gap.png",
  plot = dumbbell_plot,
  width = 11,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggsave(
  "06_Figures/Figure_6_Health_Gap.pdf",
  plot = dumbbell_plot,
  width = 11,
  height = 12,
  bg = "white"
)
