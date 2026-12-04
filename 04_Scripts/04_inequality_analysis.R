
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
