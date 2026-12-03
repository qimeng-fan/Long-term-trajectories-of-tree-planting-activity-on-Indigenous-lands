if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# DML robustness: directional-consistency plot
# Keep the four trajectories separate but draw them in one coordinate panel
# Directional consistency =
# alternative configurations with the same sign as the RF Full baseline /
# total successful and comparable alternative configurations


# Packages

need_pkgs <- c(
  "dplyr",
  "readr",
  "ggplot2",
  "scales",
  "tidyr",
  "svglite"
)

to_install <- need_pkgs[
  !sapply(need_pkgs, requireNamespace, quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

library(dplyr)
library(readr)
library(ggplot2)
library(scales)
library(tidyr)
library(svglite)


# Font settings

if (.Platform$OS.type == "windows") {
  windowsFonts(
    Arial = windowsFont("Arial")
  )
}

base_family <- "Arial"
base_size_pt <- 7.5


# Paths

result_dir <- results_dir

figure_dir <- file.path(figures_dir, "robustness")

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

compare_file <- file.path(
  result_dir,
  "15_DML稳健性检验_相对基准模型比较.csv"
)

if (!file.exists(compare_file)) {
  stop("找不到文件：", compare_file)
}


# Read robustness comparison results

robust_compare <- read_csv(
  compare_file,
  show_col_types = FALSE
)

cat("\n===== 文件字段 =====\n")
print(names(robust_compare))

cat("\n结果总行数：", nrow(robust_compare), "\n")


# 5. Twenty countries shown in the main DML result figure
# Order matches the main DML bar chart

keep_countries <- c(
  "PAN", "VNM", "THA", "IDN", "CHN",
  "ARG", "AUS", "DZA", "IRN", "COD",
  "VEN", "HND", "MEX", "PRY", "MAR",
  "MYS", "GAB", "KHM", "CMR", "NGA"
)


# 6. Trajectory order and legend labels

trajectory_order <- c(
  "recurrent_hot",
  "recurrent_cold",
  "longterm_cold",
  "no_clear"
)

trajectory_label <- c(
  "recurrent_hot"  = "Recurrent hot spots",
  "recurrent_cold" = "Recurrent cold spots",
  "longterm_cold"  = "Long-term cold spots",
  "no_clear"       = "No clear pattern"
)


# 7. Remove the baseline model from the denominator
# RF Full is the reference only and is not counted in the consistency denominator

robust_alt <- robust_compare %>%
  filter(
    Country %in% keep_countries,
    Trajectory %in% trajectory_order
  ) %>%
  filter(
    !(
      Learner == "random_forest" &
        Control_Set == "full_controls"
    )
  )


# 8. Keep alternative configurations that can be compared with the baseline
# TRUE  = same sign as the baseline
# FALSE = opposite sign from the baseline
# NA    = not comparable and excluded from the consistency calculation

robust_comparable <- robust_alt %>%
  filter(
    !is.na(same_sign_as_RF_full)
  )


# 9. Directional consistency for each country × trajectory

consistency_df <- robust_comparable %>%
  group_by(
    Country,
    Trajectory
  ) %>%
  summarise(
    n_same = sum(
      same_sign_as_RF_full == TRUE,
      na.rm = TRUE
    ),

    n_opposite = sum(
      same_sign_as_RF_full == FALSE,
      na.rm = TRUE
    ),

    n_compared = n(),

    consistency_rate = n_same / n_compared,

    comparison_label = paste0(
      n_same,
      "/",
      n_compared
    ),

    .groups = "drop"
  ) %>%
  mutate(
    Country = factor(
      Country,
      levels = keep_countries
    ),

    Trajectory = factor(
      Trajectory,
      levels = trajectory_order
    ),

    Trajectory_label = recode(
      as.character(Trajectory),
      !!!trajectory_label
    ),

    Trajectory_label = factor(
      Trajectory_label,
      levels = unname(
        trajectory_label[trajectory_order]
      )
    )
  )


# Check results

cat("\n===== 各国家 × 轨迹方向一致率 =====\n")

print(
  consistency_df %>%
    arrange(
      Trajectory,
      Country
    ),
  n = Inf
)


cat("\n===== 各轨迹总体一致率 =====\n")

trajectory_summary <- consistency_df %>%
  group_by(
    Trajectory_label
  ) %>%
  summarise(
    mean_consistency = mean(
      consistency_rate,
      na.rm = TRUE
    ),

    median_consistency = median(
      consistency_rate,
      na.rm = TRUE
    ),

    n_country = n_distinct(
      Country
    ),

    .groups = "drop"
  )

print(
  trajectory_summary,
  n = Inf
)


# Plot mappings
# Use point shapes and fill shades to distinguish the four trajectories

trajectory_shapes <- c(
  "Recurrent hot spots"  = 21,
  "Recurrent cold spots" = 22,
  "Long-term cold spots" = 24,
  "No clear pattern"     = 23
)

trajectory_fills <- c(
  "Recurrent hot spots"  = "#355C7D",
  "Recurrent cold spots" = "#6688A5",
  "Long-term cold spots" = "#9EB4C7",
  "No clear pattern"     = "#D1DDE7"
)

trajectory_border <- "#355C7D"

pd <- position_dodge(
  width = 0.68
)


# Plot
# Draw all four trajectories in one coordinate panel

p_consistency_onebox <- ggplot(
  consistency_df,
  aes(
    x = Country,
    y = consistency_rate,
    group = Trajectory_label,
    shape = Trajectory_label,
    fill = Trajectory_label
  )
) +

  # 100% reference line
  geom_hline(
    yintercept = 1,
    color = "#B5B5B5",
    linewidth = 0.30
  ) +

  # 75% reference line
  geom_hline(
    yintercept = 0.75,
    color = "#CECECE",
    linewidth = 0.30,
    linetype = "dashed"
  ) +

  # Light vertical guides
  geom_segment(
    aes(
      xend = Country,
      y = 0,
      yend = consistency_rate
    ),
    color = "#E5EDF3",
    linewidth = 0.34,
    position = pd,
    show.legend = FALSE
  ) +

  # Consistency points for the four trajectories
  geom_point(
    size = 2.8,
    stroke = 0.48,
    color = trajectory_border,
    position = pd
  ) +

  # Point shapes
  scale_shape_manual(
    values = trajectory_shapes,
    breaks = names(trajectory_shapes),
    name = "Afforestation trajectory"
  ) +

  # Point fill
  scale_fill_manual(
    values = trajectory_fills,
    breaks = names(trajectory_fills),
    name = "Afforestation trajectory"
  ) +

  # Y axis
  scale_y_continuous(
    limits = c(
      0,
      1.05
    ),

    breaks = c(
      0,
      0.25,
      0.50,
      0.75,
      1
    ),

    labels = percent_format(
      accuracy = 1
    ),

    expand = expansion(
      mult = c(
        0,
        0.02
      )
    )
  ) +

  # X axis
  scale_x_discrete(
    drop = FALSE
  ) +

  labs(
    x = NULL,
    y = "Directional consistency"
  ) +

  theme_minimal(
    base_family = base_family,
    base_size = base_size_pt
  ) +

  theme(
    panel.grid.minor = element_blank(),

    panel.grid.major.x = element_blank(),

    panel.grid.major.y = element_line(
      color = "#EEEEEE",
      linewidth = 0.25
    ),

    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.30
    ),

    axis.text.x = element_text(
      family = base_family,
      face = "italic",
      color = "black",
      size = base_size_pt * 0.90,
      angle = 45,
      hjust = 1,
      vjust = 1
    ),

    axis.text.y = element_text(
      family = base_family,
      face = "plain",
      color = "black",
      size = base_size_pt * 0.90
    ),

    axis.title.y = element_text(
      family = base_family,
      face = "plain",
      color = "black",
      size = base_size_pt
    ),

    axis.ticks.x = element_blank(),

    # Legend position
    legend.position = "top",

    legend.direction = "horizontal",

    legend.justification = "center",

    legend.box.just = "center",

    legend.title = element_text(
      family = base_family,
      face = "plain",
      color = "black",
      size = base_size_pt,
      margin = margin(
        r = 7
      )
    ),

    legend.text = element_text(
      family = base_family,
      face = "plain",
      color = "black",
      size = base_size_pt * 0.92
    ),

    legend.key = element_blank(),

    legend.key.width = grid::unit(
      0.42,
      "cm"
    ),

    legend.key.height = grid::unit(
      0.36,
      "cm"
    ),

    legend.spacing.x = grid::unit(
      0.10,
      "cm"
    ),

    legend.margin = margin(
      t = 0,
      r = 0,
      b = 3,
      l = 0
    ),

    panel.background = element_rect(
      fill = "white",
      color = NA
    ),

    plot.background = element_rect(
      fill = "white",
      color = NA
    ),

    plot.margin = margin(
      5,
      5,
      5,
      5
    )
  ) +

  # Keep one combined legend
  guides(
    shape = guide_legend(
      title.position = "left",
      title.hjust = 0,
      nrow = 1,
      byrow = TRUE,
      order = 1,

      override.aes = list(
        size = 3.2,
        stroke = 0.50,
        color = trajectory_border,
        fill = unname(
          trajectory_fills
        )
      )
    ),

    fill = "none"
  )


# Display figure

print(
  p_consistency_onebox
)


# Optional n_same / n_compared labels
# Off by default to keep the figure uncluttered

# p_consistency_onebox_label <- p_consistency_onebox +
#   geom_text(
#     aes(
#       label = comparison_label,
#       group = Trajectory_label
#     ),
#     position = pd,
#     vjust = -0.65,
#     size = 2.1,
#     color = "#555555",
#     family = base_family,
#     show.legend = FALSE
#   )
# print(p_consistency_onebox_label)


# Save outputs

out_pdf <- file.path(
  figure_dir,
  "稳健性检验_四类轨迹方向一致率_专业图例版.pdf"
)

out_png <- file.path(
  figure_dir,
  "稳健性检验_四类轨迹方向一致率_专业图例版.png"
)

out_svg <- file.path(
  figure_dir,
  "稳健性检验_四类轨迹方向一致率_专业图例版.svg"
)

out_csv <- file.path(
  result_dir,
  "16_DML稳健性检验_四类轨迹方向一致率.csv"
)


ggsave(
  filename = out_pdf,
  plot = p_consistency_onebox,
  device = cairo_pdf,
  width = 9.2,
  height = 3.8,
  units = "in",
  bg = "white"
)


ggsave(
  filename = out_png,
  plot = p_consistency_onebox,
  width = 9.2,
  height = 3.8,
  units = "in",
  dpi = 600,
  bg = "white"
)


svglite::svglite(
  file = out_svg,
  width = 9.2,
  height = 3.8,
  bg = "white"
)

print(
  p_consistency_onebox
)

dev.off()


write_excel_csv(
  consistency_df,
  out_csv
)


cat("\n========================================\n")
cat("四类轨迹方向一致率图绘制完成。\n")
cat("PDF：", out_pdf, "\n")
cat("PNG：", out_png, "\n")
cat("SVG：", out_svg, "\n")
cat("CSV：", out_csv, "\n")
cat("图对象：p_consistency_onebox\n")
cat("========================================\n")
