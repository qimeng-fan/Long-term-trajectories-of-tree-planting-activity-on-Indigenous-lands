# ============================================================
# 2_DML forest plot — 按洲分组
#
# 保留当前版本：
# 1. 国家交替浅灰背景
# 2. 无默认网格线
# 3. 图例只显示方块
# 4. CI 细线
# 5. 极端 CI 以 Estimate 为中心对称截断
# 6. 截断端空心菱形 + 真实 CI 值
# 7. 同时输出：
#    a. 无高斯晕圈
#    b. 含高斯晕圈
#
# 新增：
# 8. 国家按洲分组
# 9. 洲之间留间隔
# 10. 每组顶部标注洲名
# 11. 文件夹和文件均以 2 开头
# 12. 自动避免覆盖
# ============================================================


# ============================================================
# 0. 包
# ============================================================

packages <- c(
  "ggplot2",
  "dplyr",
  "countrycode"
)

new_packages <- packages[
  !(packages %in% installed.packages()[, "Package"])
]

if (length(new_packages) > 0) {
  
  install.packages(
    new_packages,
    dependencies = TRUE
  )
}

library(ggplot2)
library(dplyr)
library(countrycode)
library(grid)


# ============================================================
# 1. 数据
# ============================================================

input_file <- paste0(
  "D:/项目集/原住民土地上造林轨迹/",
  "结果输出/06d_DML可靠结果_剔除数值爆炸.csv"
)

df <- read.csv(
  input_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\n列名：\n")
print(names(df))


# ============================================================
# 2. 自动识别 CI
# ============================================================

find_first_existing <- function(
    candidates,
    data_names
) {
  
  hit <- candidates[
    candidates %in% data_names
  ]
  
  if (length(hit) == 0) {
    return(NA_character_)
  }
  
  hit[1]
}


lower_candidates <- c(
  "CI_low",
  "CI_lower",
  "CI95_low",
  "CI_95_low",
  "ci_low",
  "ci_lower",
  "conf.low",
  "lower",
  "lower_ci",
  "lwr"
)

upper_candidates <- c(
  "CI_high",
  "CI_upper",
  "CI95_high",
  "CI_95_high",
  "ci_high",
  "ci_upper",
  "conf.high",
  "upper",
  "upper_ci",
  "upr"
)


ci_low_col <- find_first_existing(
  lower_candidates,
  names(df)
)

ci_high_col <- find_first_existing(
  upper_candidates,
  names(df)
)


if (
  is.na(ci_low_col) |
  is.na(ci_high_col)
) {
  
  stop(
    "没有自动识别到 CI 列名。"
  )
}


if (!"P" %in% names(df)) {
  
  stop(
    "没有找到 P 列。"
  )
}


# ============================================================
# 3. 数据整理
#
# ATE / CI -> percentage points
# ============================================================

plot_df <- data.frame(
  
  Country_ISO3 =
    toupper(df$Country),
  
  Country =
    countrycode(
      df$Country,
      origin = "iso3c",
      destination = "country.name"
    ),
  
  Type =
    df$Trajectory,
  
  Estimate =
    df$ATE * 100,
  
  P_value =
    df$P,
  
  CI_low =
    df[[ci_low_col]] * 100,
  
  CI_high =
    df[[ci_high_col]] * 100,
  
  stringsAsFactors = FALSE
  
) %>%
  
  filter(
    !is.na(Country),
    !is.na(Type),
    !is.na(Estimate),
    !is.na(P_value),
    !is.na(CI_low),
    !is.na(CI_high)
  )


# ============================================================
# 4. 类型名称
# ============================================================

plot_df <- plot_df %>%
  
  mutate(
    
    Type = recode(
      
      Type,
      
      "longterm_cold" =
        "Long-term cold",
      
      "no_clear" =
        "No clear pattern",
      
      "recurrent_cold" =
        "Recurrent cold",
      
      "recurrent_hot" =
        "Recurrent hot",
      
      "other_minor" =
        "Other minor classes",
      
      "other_minor_classes" =
        "Other minor classes"
    ),
    
    Country = ifelse(
      Country == "Congo - Kinshasa",
      "DR Congo",
      Country
    )
  )


type_levels <- c(
  "Recurrent hot",
  "Recurrent cold",
  "Long-term cold",
  "No clear pattern",
  "Other minor classes"
)

plot_df <- plot_df %>%
  
  mutate(
    
    Type = factor(
      Type,
      levels = type_levels
    )
  )


# ============================================================
# 5. 洲别
#
# 当前 DML 国家明确分成：
#
# Asia
# Africa
# North America
# South America
# Oceania
#
# Central America 国家归 North America。
# ============================================================

plot_df <- plot_df %>%
  
  mutate(
    
    Continent = case_when(
      
      Country_ISO3 %in% c(
        "CHN",
        "IDN",
        "THA",
        "VNM",
        "IRN",
        "KHM",
        "MYS"
      ) ~
        "Asia",
      
      
      Country_ISO3 %in% c(
        "CMR",
        "COD",
        "DZA",
        "GAB",
        "MAR",
        "NGA"
      ) ~
        "Africa",
      
      
      Country_ISO3 %in% c(
        "HND",
        "MEX",
        "PAN"
      ) ~
        "North America",
      
      
      Country_ISO3 %in% c(
        "ARG",
        "VEN",
        "PRY"
      ) ~
        "South America",
      
      
      Country_ISO3 %in% c(
        "AUS"
      ) ~
        "Oceania",
      
      
      TRUE ~
        NA_character_
    )
  )


# ------------------------------------------------------------
# 防止有国家漏分洲
# ------------------------------------------------------------

missing_continent <- plot_df %>%
  
  filter(
    is.na(Continent)
  ) %>%
  
  distinct(
    Country_ISO3,
    Country
  )


if (nrow(missing_continent) > 0) {
  
  print(
    missing_continent
  )
  
  stop(
    "有国家没有分配洲别，请检查上面的 Continent 映射。"
  )
}


# ============================================================
# 6. 洲顺序
#
# 尽量保持当前图从亚洲国家开始的阅读顺序
# ============================================================

continent_levels <- c(
  "Asia",
  "Africa",
  "North America",
  "South America",
  "Oceania"
)


plot_df <- plot_df %>%
  
  mutate(
    
    Continent = factor(
      Continent,
      levels = continent_levels
    )
  )


# ============================================================
# 7. 洲内国家顺序
#
# 保持源数据中原有顺序。
# 不额外按效应重新排序。
# ============================================================

source_country_order <- unique(
  plot_df$Country
)


country_key <- plot_df %>%
  
  distinct(
    Country,
    Country_ISO3,
    Continent
  ) %>%
  
  mutate(
    
    source_order =
      match(
        Country,
        source_country_order
      )
  ) %>%
  
  arrange(
    Continent,
    source_order
  )


# ============================================================
# 8. 为洲之间增加真实空白间隔
# ============================================================

continent_gap <- 0.85


country_key <- country_key %>%
  
  mutate(
    
    continent_index =
      as.integer(
        Continent
      ),
    
    row_global =
      row_number(),
    
    y_from_top =
      
      row_global +
      
      (
        continent_index -
          1
      ) *
      continent_gap
  )


max_y_from_top <- max(
  country_key$y_from_top
)


country_key <- country_key %>%
  
  mutate(
    
    y_center =
      
      max_y_from_top -
      y_from_top +
      1
  )


# ============================================================
# 9. 洲标题位置
#
# 每个洲标题放在该洲第一国上方的空白处
# ============================================================

continent_label_df <- country_key %>%
  
  group_by(
    Continent
  ) %>%
  
  summarise(
    
    y_label =
      max(y_center) +
      0.62,
    
    .groups =
      "drop"
  )


# ============================================================
# 10. 将 Y 坐标加入主数据
# ============================================================

plot_df <- plot_df %>%
  
  left_join(
    
    country_key %>%
      select(
        Country,
        y_center
      ),
    
    by =
      "Country"
  )


# ============================================================
# 11. 国家内部 trajectory 错开
# ============================================================

type_offset <- c(
  
  "Recurrent hot" =
    0.27,
  
  "Recurrent cold" =
    0.09,
  
  "Long-term cold" =
    -0.09,
  
  "No clear pattern" =
    -0.27,
  
  "Other minor classes" =
    -0.27
)


plot_df <- plot_df %>%
  
  mutate(
    
    y_plot =
      
      y_center +
      
      type_offset[
        as.character(Type)
      ]
  )


# ============================================================
# 12. 显著性
# ============================================================

plot_df <- plot_df %>%
  
  mutate(
    
    sig_star = case_when(
      
      P_value < 0.001 ~ "***",
      
      P_value < 0.01 ~ "**",
      
      P_value < 0.05 ~ "*",
      
      TRUE ~ ""
    )
  )


# ============================================================
# 13. 极端 CI
# ============================================================

cut_trigger_left  <- -100
cut_trigger_right <-   60


plot_df <- plot_df %>%
  
  mutate(
    
    extreme_ci =
      
      CI_low <
      cut_trigger_left |
      
      CI_high >
      cut_trigger_right,
    
    
    true_CI_width =
      CI_high -
      CI_low,
    
    
    true_left_half =
      Estimate -
      CI_low,
    
    
    true_right_half =
      CI_high -
      Estimate
  )


# ============================================================
# 14. 普通 CI 最大宽度
# ============================================================

ordinary_df <- plot_df %>%
  
  filter(
    !extreme_ci
  )


ordinary_max_width <- max(
  
  ordinary_df$true_CI_width,
  
  na.rm = TRUE
)


if (!is.finite(
  ordinary_max_width
)) {
  
  stop(
    "无法计算普通 CI 最大长度。"
  )
}


# ============================================================
# 15. 极端 CI 显示长度
# ============================================================

extreme_width_multiplier <- 1.06


extreme_display_width <-
  
  ordinary_max_width *
  
  extreme_width_multiplier


extreme_display_half <-
  
  extreme_display_width / 2


cat(
  "\n普通最长 CI：",
  round(
    ordinary_max_width,
    2
  ),
  "\n极端 CI 显示宽度：",
  round(
    extreme_display_width,
    2
  ),
  "\n"
)


# ============================================================
# 16. 极端 CI 以方块为中心对称截断
#
# 方块永远为真实 Estimate
# ============================================================

plot_df <- plot_df %>%
  
  mutate(
    
    Estimate_plot =
      Estimate,
    
    
    symmetric_half = case_when(
      
      extreme_ci ~
        
        pmin(
          extreme_display_half,
          true_left_half,
          true_right_half
        ),
      
      TRUE ~
        NA_real_
    ),
    
    
    CI_low_plot = case_when(
      
      extreme_ci ~
        
        Estimate -
        symmetric_half,
      
      TRUE ~
        CI_low
    ),
    
    
    CI_high_plot = case_when(
      
      extreme_ci ~
        
        Estimate +
        symmetric_half,
      
      TRUE ~
        CI_high
    ),
    
    
    left_was_cut =
      
      CI_low <
      CI_low_plot -
      1e-8,
    
    
    right_was_cut =
      
      CI_high >
      CI_high_plot +
      1e-8
  )


# ============================================================
# 17. 截断端
# ============================================================

left_cut_df <- plot_df %>%
  
  filter(
    left_was_cut
  ) %>%
  
  transmute(
    
    Country,
    Type,
    y_plot,
    
    x_diamond =
      CI_low_plot,
    
    true_value =
      sprintf(
        "%.0f",
        CI_low
      )
  )


right_cut_df <- plot_df %>%
  
  filter(
    right_was_cut
  ) %>%
  
  transmute(
    
    Country,
    Type,
    y_plot,
    
    x_diamond =
      CI_high_plot,
    
    true_value =
      sprintf(
        "%.0f",
        CI_high
      )
  )


# ============================================================
# 18. 星号位置
# ============================================================

star_df <- plot_df %>%
  
  filter(
    sig_star != ""
  ) %>%
  
  mutate(
    
    star_y =
      y_plot +
      0.060
  )


# ============================================================
# 19. 配色
# ============================================================

type_colors <- c(
  
  "Recurrent hot" =
    "#FDAE61",
  
  "Recurrent cold" =
    "#4393C3",
  
  "Long-term cold" =
    "#2166AC",
  
  "No clear pattern" =
    "#CFC2E8",
  
  "Other minor classes" =
    "#D9D9D9"
)


# ============================================================
# 20. 国家交替阴影
#
# 每个洲重新开始交替
# ============================================================

country_band_df <- country_key %>%
  
  group_by(
    Continent
  ) %>%
  
  mutate(
    
    row_in_continent =
      row_number(),
    
    shaded =
      row_in_continent %% 2 == 1,
    
    ymin =
      y_center -
      0.46,
    
    ymax =
      y_center +
      0.46
  ) %>%
  
  ungroup() %>%
  
  filter(
    shaded
  )


# ============================================================
# 21. X 轴
# ============================================================

display_x_min <- min(
  
  c(
    plot_df$Estimate_plot,
    plot_df$CI_low_plot
  ),
  
  na.rm = TRUE
)


display_x_max <- max(
  
  c(
    plot_df$Estimate_plot,
    plot_df$CI_high_plot
  ),
  
  na.rm = TRUE
)


axis_padding <- 8


axis_min <- floor(
  
  (
    display_x_min -
      axis_padding
  ) / 10
  
) * 10


axis_max <- ceiling(
  
  (
    display_x_max +
      axis_padding
  ) / 10
  
) * 10


axis_breaks <- seq(
  
  ceiling(
    axis_min / 20
  ) * 20,
  
  floor(
    axis_max / 20
  ) * 20,
  
  by = 20
)


# ============================================================
# 22. Y 轴
# ============================================================

country_axis_df <- country_key %>%
  
  arrange(
    y_center
  )


y_min_plot <-
  
  min(
    country_key$y_center
  ) -
  0.50


y_max_plot <-
  
  max(
    continent_label_df$y_label
  ) +
  0.30


# ============================================================
# 23. 洲标题的 X 位置
# ============================================================

continent_label_x <-
  
  axis_min +
  
  1.8


# ============================================================
# 24. Gaussian glow
# ============================================================

make_gaussian_glow <- function(
    
  hex_colour,
  
  n = 320,
  
  alpha_max = 0.58,
  
  sigma = 0.33
) {
  
  xy <- seq(
    -1,
    1,
    length.out = n
  )
  
  
  xx <- matrix(
    rep(
      xy,
      each = n
    ),
    nrow = n
  )
  
  
  yy <- matrix(
    rep(
      xy,
      times = n
    ),
    nrow = n
  )
  
  
  rr <- sqrt(
    xx^2 +
      yy^2
  )
  
  
  alpha <-
    
    alpha_max *
    
    exp(
      -(
        rr^2
      ) /
        (
          2 *
            sigma^2
        )
    )
  
  
  alpha[
    rr > 1
  ] <- 0
  
  
  rgb_value <- col2rgb(
    hex_colour
  )
  
  
  red_value <-
    rgb_value[1, 1] / 255
  
  green_value <-
    rgb_value[2, 1] / 255
  
  blue_value <-
    rgb_value[3, 1] / 255
  
  
  colour_matrix <- matrix(
    
    rgb(
      
      red =
        red_value,
      
      green =
        green_value,
      
      blue =
        blue_value,
      
      alpha =
        as.vector(
          alpha
        )
    ),
    
    nrow = n,
    
    ncol = n
  )
  
  
  rasterGrob(
    colour_matrix,
    interpolate = TRUE
  )
}


hot_glow <- make_gaussian_glow(
  
  hex_colour =
    "#F05A4A",
  
  alpha_max =
    0.58,
  
  sigma =
    0.34
)


cold_glow <- make_gaussian_glow(
  
  hex_colour =
    "#4AA3F0",
  
  alpha_max =
    0.58,
  
  sigma =
    0.34
)


# ============================================================
# 25. Gaussian glow 位置
# ============================================================

x_range_total <-
  
  axis_max -
  axis_min


y_range_total <-
  
  y_max_plot -
  y_min_plot


halo_base_x <-
  
  axis_min +
  
  0.78 *
  x_range_total


halo_base_y <-
  
  y_min_plot +
  
  0.50 *
  y_range_total


halo_x_radius <-
  
  x_range_total *
  0.040


halo_y_radius <-
  
  y_range_total *
  0.050


hot_center_x <-
  
  halo_base_x -
  
  0.45 *
  halo_x_radius


hot_center_y <-
  
  halo_base_y +
  
  0.45 *
  halo_y_radius


cold_center_x <-
  
  halo_base_x +
  
  0.45 *
  halo_x_radius


cold_center_y <-
  
  halo_base_y -
  
  0.45 *
  halo_y_radius


# ============================================================
# 26. 作图函数
# ============================================================

make_continent_plot <- function(
    show_glow = FALSE
) {
  
  p <- ggplot() +
    
    
    # --------------------------------------------------------
  # 国家阴影
  # --------------------------------------------------------
  
  geom_rect(
    
    data =
      country_band_df,
    
    aes(
      
      xmin =
        -Inf,
      
      xmax =
        Inf,
      
      ymin =
        ymin,
      
      ymax =
        ymax
    ),
    
    inherit.aes =
      FALSE,
    
    fill =
      "#F5F5F5",
    
    colour =
      NA
  )
  
  
  # ----------------------------------------------------------
  # 可选 Gaussian glow
  # ----------------------------------------------------------
  
  if (show_glow) {
    
    p <- p +
      
      annotation_custom(
        
        grob =
          hot_glow,
        
        xmin =
          hot_center_x -
          halo_x_radius,
        
        xmax =
          hot_center_x +
          halo_x_radius,
        
        ymin =
          hot_center_y -
          halo_y_radius,
        
        ymax =
          hot_center_y +
          halo_y_radius
      ) +
      
      annotation_custom(
        
        grob =
          cold_glow,
        
        xmin =
          cold_center_x -
          halo_x_radius,
        
        xmax =
          cold_center_x +
          halo_x_radius,
        
        ymin =
          cold_center_y -
          halo_y_radius,
        
        ymax =
          cold_center_y +
          halo_y_radius
      )
  }
  
  
  p <- p +
    
    
    # --------------------------------------------------------
  # 0 line
  # --------------------------------------------------------
  
  geom_vline(
    
    xintercept =
      0,
    
    linewidth =
      0.42,
    
    colour =
      "black"
  ) +
    
    
    # --------------------------------------------------------
  # CI
  # --------------------------------------------------------
  
  geom_segment(
    
    data =
      plot_df,
    
    aes(
      
      x =
        CI_low_plot,
      
      xend =
        CI_high_plot,
      
      y =
        y_plot,
      
      yend =
        y_plot,
      
      colour =
        Type
    ),
    
    linewidth =
      0.45,
    
    alpha =
      0.90,
    
    lineend =
      "butt",
    
    show.legend =
      FALSE
  ) +
    
    
    # --------------------------------------------------------
  # Estimate
  # --------------------------------------------------------
  
  geom_point(
    
    data =
      plot_df,
    
    aes(
      
      x =
        Estimate_plot,
      
      y =
        y_plot,
      
      colour =
        Type
    ),
    
    shape =
      15,
    
    size =
      2.35,
    
    stroke =
      0,
    
    show.legend =
      TRUE
  ) +
    
    
    # --------------------------------------------------------
  # 左截断菱形
  # --------------------------------------------------------
  
  geom_point(
    
    data =
      left_cut_df,
    
    aes(
      
      x =
        x_diamond,
      
      y =
        y_plot,
      
      colour =
        Type
    ),
    
    shape =
      23,
    
    fill =
      "white",
    
    size =
      2.70,
    
    stroke =
      0.68,
    
    show.legend =
      FALSE
  ) +
    
    
    # --------------------------------------------------------
  # 右截断菱形
  # --------------------------------------------------------
  
  geom_point(
    
    data =
      right_cut_df,
    
    aes(
      
      x =
        x_diamond,
      
      y =
        y_plot,
      
      colour =
        Type
    ),
    
    shape =
      23,
    
    fill =
      "white",
    
    size =
      2.70,
    
    stroke =
      0.68,
    
    show.legend =
      FALSE
  ) +
    
    
    # --------------------------------------------------------
  # 左真实值
  # --------------------------------------------------------
  
  geom_text(
    
    data =
      left_cut_df,
    
    aes(
      
      x =
        x_diamond -
        1.4,
      
      y =
        y_plot,
      
      label =
        true_value
    ),
    
    inherit.aes =
      FALSE,
    
    hjust =
      1,
    
    vjust =
      0.35,
    
    size =
      2.55,
    
    colour =
      "black",
    
    show.legend =
      FALSE
  ) +
    
    
    # --------------------------------------------------------
  # 右真实值
  # --------------------------------------------------------
  
  geom_text(
    
    data =
      right_cut_df,
    
    aes(
      
      x =
        x_diamond +
        1.4,
      
      y =
        y_plot,
      
      label =
        true_value
    ),
    
    inherit.aes =
      FALSE,
    
    hjust =
      0,
    
    vjust =
      0.35,
    
    size =
      2.55,
    
    colour =
      "black",
    
    show.legend =
      FALSE
  ) +
    
    
    # --------------------------------------------------------
  # 星号
  # --------------------------------------------------------
  
  geom_text(
    
    data =
      star_df,
    
    aes(
      
      x =
        Estimate_plot,
      
      y =
        star_y,
      
      label =
        sig_star
    ),
    
    inherit.aes =
      FALSE,
    
    colour =
      "black",
    
    size =
      2.45,
    
    fontface =
      "bold",
    
    vjust =
      0,
    
    show.legend =
      FALSE
  ) +
    
    
    # ========================================================
  # 洲标题
  #
  # 放在每一组国家上方的空白区
  # ========================================================
  
  geom_text(
    
    data =
      continent_label_df,
    
    aes(
      
      x =
        continent_label_x,
      
      y =
        y_label,
      
      label =
        Continent
    ),
    
    inherit.aes =
      FALSE,
    
    hjust =
      0,
    
    vjust =
      0.5,
    
    fontface =
      "bold",
    
    size =
      2.85,
    
    colour =
      "#333333",
    
    show.legend =
      FALSE
  ) +
    
    
    # ========================================================
  # 色彩
  # ========================================================
  
  scale_colour_manual(
    
    values =
      type_colors,
    
    breaks =
      type_levels,
    
    drop =
      TRUE
  ) +
    
    
    # ========================================================
  # Y
  # ========================================================
  
  scale_y_continuous(
    
    limits =
      c(
        y_min_plot,
        y_max_plot
      ),
    
    breaks =
      country_axis_df$y_center,
    
    labels =
      country_axis_df$Country,
    
    expand =
      expansion(
        mult =
          c(
            0,
            0
          )
      )
  ) +
    
    
    # ========================================================
  # X
  # ========================================================
  
  scale_x_continuous(
    
    limits =
      c(
        axis_min,
        axis_max
      ),
    
    breaks =
      axis_breaks,
    
    expand =
      expansion(
        mult =
          c(
            0.01,
            0.01
          )
      )
  ) +
    
    
    # ========================================================
  # Label
  # ========================================================
  
  labs(
    
    x =
      paste0(
        "Adjusted difference in trajectory probability on IPL ",
        "relative to other lands (percentage points)"
      ),
    
    y =
      NULL,
    
    colour =
      NULL
  ) +
    
    
    # ========================================================
  # Theme
  # ========================================================
  
  theme_bw(
    base_size =
      8
  ) +
    
    theme(
      
      # 无网格
      panel.grid =
        element_blank(),
      
      
      panel.border =
        element_rect(
          
          colour =
            "black",
          
          fill =
            NA,
          
          linewidth =
            0.353
        ),
      
      
      # 国家名字
      axis.text.y =
        element_text(
          
          size =
            8,
          
          colour =
            "black"
        ),
      
      
      # 去掉 Y tick
      axis.ticks.y =
        element_blank(),
      
      
      axis.text.x =
        element_text(
          
          size =
            8,
          
          colour =
            "black"
        ),
      
      
      axis.title.x =
        element_text(
          
          size =
            8,
          
          colour =
            "black",
          
          margin =
            margin(
              t = 5
            )
        ),
      
      
      # 图例
      legend.position =
        "top",
      
      legend.direction =
        "horizontal",
      
      legend.justification =
        "left",
      
      legend.text =
        element_text(
          size =
            7
        ),
      
      legend.key =
        element_blank(),
      
      legend.key.size =
        grid::unit(
          0.32,
          "cm"
        ),
      
      legend.spacing.x =
        grid::unit(
          0.10,
          "cm"
        ),
      
      
      plot.margin =
        margin(
          
          t = 8,
          
          r = 25,
          
          b = 8,
          
          l = 8
        )
    ) +
    
    
    # ========================================================
  # 图例只显示方块
  # ========================================================
  
  guides(
    
    colour =
      guide_legend(
        
        nrow =
          1,
        
        byrow =
          TRUE,
        
        override.aes =
          list(
            
            shape =
              15,
            
            size =
              3,
            
            linewidth =
              0,
            
            alpha =
              1
          )
      )
  )
  
  
  return(
    p
  )
}


# ============================================================
# 27. 两个版本
# ============================================================

p2_no_glow <- make_continent_plot(
  show_glow = FALSE
)

p2_with_glow <- make_continent_plot(
  show_glow = TRUE
)


# ============================================================
# 28. 屏幕显示
# ============================================================

print(
  p2_no_glow
)

print(
  p2_with_glow
)


# ============================================================
# 29. 输出目录
# ============================================================

output_parent <- paste0(
  "D:/项目集/原住民土地上造林轨迹/",
  "图像输出"
)


if (!dir.exists(
  output_parent
)) {
  
  dir.create(
    output_parent,
    recursive = TRUE
  )
}


# ============================================================
# 30. 日期时间
#
# 例：
# 20260923_2314
# ============================================================

datetime_tag <- format(
  Sys.time(),
  "%Y%m%d_%H%M"
)


# ============================================================
# 31. 文件夹
#
# 必须以 2 开头
#
# 如果刚好重名：
# 自动 _v02、_v03...
# ============================================================

folder_base <- paste0(
  
  "2_DML森林图_按洲分组_",
  
  datetime_tag
)


output_dir <- file.path(
  output_parent,
  folder_base
)


version_id <- 1


while (
  dir.exists(
    output_dir
  )
) {
  
  version_id <-
    version_id +
    1
  
  
  output_dir <- file.path(
    
    output_parent,
    
    paste0(
      folder_base,
      "_v",
      sprintf(
        "%02d",
        version_id
      )
    )
  )
}


dir.create(
  output_dir,
  recursive = TRUE
)


cat(
  "\n新建文件夹：\n",
  output_dir,
  "\n"
)


# ============================================================
# 32. 文件名
#
# 全部以 2 开头
# ============================================================

file_no_glow <- paste0(
  
  "2a_DML森林图_按洲分组_无高斯晕圈_",
  
  datetime_tag
)


file_with_glow <- paste0(
  
  "2b_DML森林图_按洲分组_含高斯晕圈_",
  
  datetime_tag
)


# ============================================================
# 33. SVG 包检查
# ============================================================

if (!requireNamespace(
  "svglite",
  quietly = TRUE
)) {
  
  install.packages(
    "svglite"
  )
}


# ============================================================
# 34. 无高斯晕圈 PDF
# ============================================================

ggsave(
  
  filename =
    file.path(
      output_dir,
      paste0(
        file_no_glow,
        ".pdf"
      )
    ),
  
  plot =
    p2_no_glow,
  
  device =
    cairo_pdf,
  
  width =
    8.5,
  
  height =
    6.5,
  
  units =
    "in"
)


# ============================================================
# 35. 无高斯晕圈 SVG
# ============================================================

ggsave(
  
  filename =
    file.path(
      output_dir,
      paste0(
        file_no_glow,
        ".svg"
      )
    ),
  
  plot =
    p2_no_glow,
  
  device =
    svglite::svglite,
  
  width =
    8.5,
  
  height =
    6.5,
  
  units =
    "in"
)


# ============================================================
# 36. 含高斯晕圈 PDF
# ============================================================

ggsave(
  
  filename =
    file.path(
      output_dir,
      paste0(
        file_with_glow,
        ".pdf"
      )
    ),
  
  plot =
    p2_with_glow,
  
  device =
    cairo_pdf,
  
  width =
    8.5,
  
  height =
    6.5,
  
  units =
    "in"
)


# ============================================================
# 37. 含高斯晕圈 SVG
# ============================================================

ggsave(
  
  filename =
    file.path(
      output_dir,
      paste0(
        file_with_glow,
        ".svg"
      )
    ),
  
  plot =
    p2_with_glow,
  
  device =
    svglite::svglite,
  
  width =
    8.5,
  
  height =
    6.5,
  
  units =
    "in"
)


# ============================================================
# 38. 输出确认
# ============================================================

cat(
  "\n============================================================\n"
)

cat(
  "按洲分组版本保存完成\n"
)

cat(
  "============================================================\n\n"
)

cat(
  "文件夹：\n",
  output_dir,
  "\n\n"
)

cat(
  "1. ",
  file.path(
    output_dir,
    paste0(
      file_no_glow,
      ".pdf"
    )
  ),
  "\n"
)

cat(
  "2. ",
  file.path(
    output_dir,
    paste0(
      file_no_glow,
      ".svg"
    )
  ),
  "\n"
)

cat(
  "3. ",
  file.path(
    output_dir,
    paste0(
      file_with_glow,
      ".pdf"
    )
  ),
  "\n"
)

cat(
  "4. ",
  file.path(
    output_dir,
    paste0(
      file_with_glow,
      ".svg"
    )
  ),
  "\n"
)