if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Overlay bar chart for reliable DML estimates
# All trajectories shown as overlaid bars
# Only Recurrent hot keeps CI and significance labels
# CI is centered on the hot bar; stars sit on the hot bar top

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
})

# Font

base_font <- "serif"

# Read data

result_dir <- results_dir

dml <- read_csv(
  file.path(result_dir, "06d_DML可靠结果_剔除数值爆炸.csv"),
  show_col_types = FALSE
)

# Clean data

traj_levels <- c(
  "Recurrent hot",
  "Recurrent cold",
  "No clear pattern",
  "Long-term cold"
)

dml_plot <- dml %>%
  mutate(
    trajectory_label = case_when(
      Trajectory == "recurrent_hot"  ~ "Recurrent hot",
      Trajectory == "recurrent_cold" ~ "Recurrent cold",
      Trajectory == "no_clear"       ~ "No clear pattern",
      Trajectory == "longterm_cold"  ~ "Long-term cold",
      TRUE ~ Trajectory
    ),
    trajectory_label = factor(
      trajectory_label,
      levels = traj_levels
    ),
    ATE_pp     = ATE * 100,
    CI_low_pp  = CI_low * 100,
    CI_high_pp = CI_high * 100,
    abs_ate    = abs(ATE_pp),
    sig_label = case_when(
      P < 0.001 ~ "***",
      P < 0.01  ~ "**",
      P < 0.05  ~ "*",
      TRUE ~ ""
    )
  )

# Country order
#    Prefer Recurrent hot ATE; if absent, use mean ATE

country_rank <- dml_plot %>%
  group_by(Country) %>%
  summarise(
    hot_ate = if (any(trajectory_label == "Recurrent hot")) {
      ATE_pp[trajectory_label == "Recurrent hot"][1]
    } else {
      NA_real_
    },
    mean_ate = mean(ATE_pp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    rank_score = if_else(!is.na(hot_ate), hot_ate, mean_ate)
  ) %>%
  arrange(desc(rank_score))

country_order <- country_rank$Country

# Visual cap

cap_pp <- 40

overlay_df <- dml_plot %>%
  mutate(
    Country = factor(Country, levels = country_order),

    ATE_plot     = pmax(pmin(ATE_pp, cap_pp), -cap_pp),
    CI_low_plot  = pmax(CI_low_pp, -cap_pp),
    CI_high_plot = pmin(CI_high_pp, cap_pp),

    clipped_high = ATE_pp > cap_pp,
    clipped_low  = ATE_pp < -cap_pp,

    text_label = case_when(
      clipped_high ~ paste0(">", cap_pp),
      clipped_low  ~ paste0("<-", cap_pp),
      sig_label != "" ~ sig_label,
      TRUE ~ ""
    )
  ) %>%
  arrange(Country, desc(abs_ate)) %>%
  mutate(
    x_num = match(Country, country_order)
  )

# only recurrent hot keeps CI + labels
hot_df <- overlay_df %>%
  filter(trajectory_label == "Recurrent hot") %>%
  mutate(
    # Put significance / clipping labels at the top of the hot bar
    text_y = case_when(
      ATE_plot >= 0 ~ ATE_plot + 2.2,
      ATE_plot <  0 ~ ATE_plot - 2.2
    )
  )

# Colors
#    hot = orange
#    cold = purple shades

traj_cols <- c(
  "Recurrent hot"    = "#F57C00",  # 更饱和的橙
  "Recurrent cold"   = "#CFA7F5",  # 更饱和的浅紫
  "No clear pattern" = "#ECECEC",  # 仍然很浅
  "Long-term cold"   = "#8E4FD1"   # 更饱和的紫
)

# Pale grey, close to white
anno_grey <- "#D8D8D8"

# Plot

p_overlay <- ggplot() +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.35,
    color = "grey55"
  ) +

  # overlaid bars
  geom_col(
    data = overlay_df,
    aes(
      x = x_num,
      y = ATE_plot,
      fill = trajectory_label
    ),
    width = 0.52,   # 再瘦一点
    alpha = 0.62,
    color = NA,
    position = "identity"
  ) +

  # ONLY recurrent hot CI, centered on the hot bar
  geom_errorbar(
    data = hot_df,
    aes(
      x = x_num,
      ymin = CI_low_plot,
      ymax = CI_high_plot
    ),
    width = 0.045,
    linewidth = 0.34,
    color = anno_grey,
    alpha = 1
  ) +

  # ONLY recurrent hot significance / capped labels,
  # placed at the top of the hot bar
  geom_text(
    data = hot_df,
    aes(
      x = x_num,
      y = text_y,
      label = text_label
    ),
    size = 2.6,
    fontface = "bold",
    lineheight = 0.85,
    color = anno_grey,
    family = base_font
  ) +

  scale_fill_manual(values = traj_cols) +
  scale_x_continuous(
    breaks = seq_along(country_order),
    labels = country_order,
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(-cap_pp - 8, cap_pp + 8),
    breaks = seq(-cap_pp, cap_pp, by = 20)
  ) +
  labs(
    x = NULL,
    y = "ATE (percentage points)",
    fill = NULL
  ) +
  theme_test(base_family = base_font) +
  theme(
    text = element_text(family = base_font),

    axis.text.x = element_text(
      angle = 0,
      hjust = 0.5,
      vjust = 0.5,
      face = "italic",
      color = "black",
      size = 8
    ),
    axis.text.y = element_text(
      size = 8,
      color = "black"
    ),
    axis.title.y = element_text(
      size = 9,
      color = "black"
    ),

    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),

    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      color = "#E3E3E3",
      linewidth = 0.25
    ),

    panel.border = element_rect(
      colour = alpha("grey82", 0.9),
      fill = NA,
      linewidth = 0.4
    ),

    legend.position = "top",
    legend.direction = "horizontal",
    legend.text = element_text(size = 8),
    legend.key.size = unit(5, "mm"),

    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    plot.margin = margin(0.3, 0.3, 0.3, 0.3, unit = "cm")
  )

print(p_overlay)

# Export PDF

out_dir <- figures_dir
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

out_pdf <- file.path(
  out_dir,
  "DML可靠结果_叠放柱状图_hot误差线.pdf"
)

ggsave(
  filename = out_pdf,
  plot = p_overlay,
  width = 7.2,
  height = 3.2,
  units = "in",
  dpi = 600,
  device = cairo_pdf
)

message("Saved: ", out_pdf)
