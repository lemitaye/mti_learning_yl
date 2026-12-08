# Employment categories by region in the pooled lean sample.
library(tidyverse)
source("code/helpers/fixed_employment_sample.R")
source("code/helpers/pooled_employment_sample.R")

categories <- c(
  self_employed = "Self-employed (farm/nonfarm)",
  wage_employed = "Wage employed (farm/nonfarm)",
  salary_employed = "Salary employed",
  no_activity = "Inactive / no reported activity"
)
sample <- fixed_employment_sample() |>
  filter(region != "Addis Ababa") |>
  classify_pooled_employment()
stopifnot(all(sample$employment_group %in% names(categories)))

shares <- sample |>
  count(region, employment_group) |>
  complete(region, employment_group = names(categories), fill = list(n = 0L)) |>
  group_by(region) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  mutate(
    region = factor(region, levels = rev(sort(unique(region)))),
    category = factor(employment_group, levels = names(categories),
                      labels = unname(categories))
  )
stopifnot(all(near(summarise(group_by(shares, region), total = sum(share))$total, 1)))

percent_label <- scales::label_percent(accuracy = 1)
plot <- ggplot(shares, aes(share, region, group = category)) +
  geom_col(aes(fill = category), width = 0.64, orientation = "y",
           position = position_stack(reverse = TRUE),
           colour = "white", linewidth = 0.25) +
  geom_text(aes(label = if_else(share > 0, percent_label(share), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 3.3, colour = "white", fontface = "bold") +
  scale_fill_manual(values = c("#19756D", "#315F89", "#9A5526", "#626C7A")) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.2), labels = percent_label,
    expand = expansion(mult = 0)
  ) +
  coord_cartesian(xlim = c(0, 1)) +
  labs(x = "Share of observations within region", y = NULL, fill = NULL,
       caption = "Percentages are rounded to the nearest whole number.") +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.text = element_text(size = 9, colour = "#253341"),
    plot.caption = element_text(size = 8, hjust = 0, colour = "#253341"),
    axis.text = element_text(colour = "#253341"),
    plot.margin = margin(8, 19, 6, 8)
  )

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
ggsave("output/figures/employ_gr.pdf", plot, device = grDevices::pdf,
       width = 175, height = 86, units = "mm", bg = "white")
print(select(shares, region, category, n, share), n = Inf)
