library(ggplot2)
library(dplyr)
library(stringr)
library(fixest)
# Extract coefficients and clustered standard errors
coef_table <- as.data.frame(coeftable(model_B_weekly))

coef_table$term <- rownames(coef_table)

# Build plotting data
plot_data <- coef_table |>
  mutate(
    week = as.integer(
      str_extract(term, "(?<=week::)-?[0-9]+")
    ),
    role = str_extract(term, "(?<=role::).*$"),
    estimate = Estimate,
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`
  ) |>
  select(week, role, estimate, lower, upper)

# Add reference week (-1)
reference_data <- data.frame(
  week = -1,
  role = c("product", "parent_brand", "category", "competitor"),
  estimate = 0,
  lower = 0,
  upper = 0
)

plot_data <- bind_rows(plot_data, reference_data)

# Set panel order and display labels
plot_data$role <- factor(
  plot_data$role,
  levels = c("product", "parent_brand", "category", "competitor"),
  labels = c("Product", "Parent Brand", "Category", "Competitor")
)

plot_data <- plot_data |>
  arrange(role, week)

head(plot_data)

# Create Figure 1
figure_1 <- ggplot(
  plot_data,
  aes(x = week, y = estimate)
) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    fill = "steelblue",
    alpha = 0.15
  ) +
  geom_line(
    color = "steelblue",
    linewidth = 0.7
  ) +
  geom_point(
    color = "steelblue",
    size = 1.8
  ) +
  geom_hline(
    yintercept = 0,
    color = "black",
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = -0.5,
    linetype = "dashed",
    color = "black"
  ) +
  facet_wrap(~ role, ncol = 2) +
  scale_x_continuous(
    breaks = -8:8
  ) +
  labs(
    title = "Wikipedia attention around FDA recalls",
    subtitle = "95% confidence intervals, clustered by event",
    x = "Weeks relative to recall",
    y = "Log-point change vs week -1"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Display Figure 1
print(figure_1)

# Save Figure 1
ggsave(
  "output/figures/figure_1_R.png",
  plot = figure_1,
  width = 10,
  height = 7,
  dpi = 300
)