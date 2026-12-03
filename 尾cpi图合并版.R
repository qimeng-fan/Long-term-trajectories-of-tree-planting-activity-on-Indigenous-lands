
# ================================================================
# Fig. 5 CPI空间共现：国家配对点线图 + 竖向箱线图
# 2×2合并完整版本 | 20261021
#
# 本次唯一绘图调整：
#   右列箱线图改为竖向
#   X轴 = 四种植树轨迹
#   Y轴 = Spatial co-occurrence (%)
#   IPL在左，Other lands在右
#
# 布局：
#   左上：High CPI 国家配对点线图
#   右上：High CPI 竖向箱线图
#   左下：CPI > 0 国家配对点线图
#   右下：CPI > 0 竖向箱线图
#
# 保持：
#   IPL #DCA07D
#   Other lands填充 #BFE0FC
#   Other lands描边 #96B6D0
#   坐标轴黑色
#   共用矩形图例
#   自动版本号，不覆盖已有文件
# ================================================================


# ================================================================
# 0. 环境
# ================================================================

rm(list = ls())
gc()

packages <- c(
  "readr",
  "dplyr",
  "tidyr",
  "ggplot2",
  "patchwork"
)

missing_packages <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(patchwork)
})

options(stringsAsFactors = FALSE)


# ================================================================
# 1. 路径和参数
# ================================================================

ROOT <- "D:/项目集/原住民土地上造林轨迹"

INPUT_PATH <- file.path(
  ROOT,
  "结果输出",
  "12_IL内外轨迹与CPI空间背景",
  "diagnostics_四项判断",
  "00_重新计算_国家级_nonzero与highCPI汇总.csv"
)

OUT_DIR <- file.path(
  ROOT,
  "图像输出",
  "CPI空间共现合并图"
)

dir.create(
  OUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!file.exists(INPUT_PATH)) {
  stop("找不到国家级输入数据：", INPUT_PATH)
}

DATE_TAG <- format(Sys.Date(), "%Y%m%d")
FONT_FAMILY <- "Arial"
DPI <- 600

FIG_WIDTH <- 12
FIG_HEIGHT <- 8.2


# ================================================================
# 2. 颜色与顺序
# ================================================================

COL_IPL_FILL <- "#DCA07D"
COL_IPL_LINE <- "#DCA07D"

COL_OTHER_FILL <- "#BFE0FC"
COL_OTHER_LINE <- "#96B6D0"

COL_AXIS <- "#000000"
COL_GRID <- "#E8E8E8"
COL_SEGMENT <- "#D5D9DE"

FILL_COLORS <- c(
  "IPL" = COL_IPL_FILL,
  "Other lands" = COL_OTHER_FILL
)

LINE_COLORS <- c(
  "IPL" = COL_IPL_LINE,
  "Other lands" = COL_OTHER_LINE
)

TRAJ_LEVELS <- c(
  "Recurrent hot",
  "Recurrent cold",
  "Long-term cold",
  "No clear pattern"
)

LAND_LEVELS <- c(
  "IPL",
  "Other lands"
)

METRIC_LEVELS <- c(
  "High CPI",
  "CPI > 0"
)


# ================================================================
# 3. 自动版本号
# ================================================================

DESCRIPTION <- "CPI空间共现点线竖向箱线合并图"
DATA_DESC <- "CPI空间共现点线箱线绘图数据"
STAT_DESC <- "CPI空间共现点线箱线统计"

get_next_version <- function(out_dir) {
  
  old_files <- list.files(
    out_dir,
    full.names = FALSE
  )
  
  if (length(old_files) == 0) {
    return(1L)
  }
  
  version_num <- suppressWarnings(
    as.integer(
      sub("_.*$", "", old_files)
    )
  )
  
  version_num <- version_num[
    !is.na(version_num)
  ]
  
  if (length(version_num) == 0) {
    return(1L)
  }
  
  max(version_num) + 1L
}

VERSION <- get_next_version(OUT_DIR)

make_outfile <- function(
    description,
    usage,
    ext
) {
  
  file.path(
    OUT_DIR,
    paste0(
      VERSION, "_",
      description, "_",
      usage, "_",
      DATE_TAG, ".",
      ext
    )
  )
}

PDF_PATH <- make_outfile(
  DESCRIPTION,
  "正式绘图",
  "pdf"
)

PNG_PATH <- make_outfile(
  DESCRIPTION,
  "正式绘图",
  "png"
)

DATA_PATH <- make_outfile(
  DATA_DESC,
  "制图数据",
  "csv"
)

STAT_PATH <- make_outfile(
  STAT_DESC,
  "统计结果",
  "csv"
)

OUTPUT_PATHS <- c(
  PDF_PATH,
  PNG_PATH,
  DATA_PATH,
  STAT_PATH
)

if (any(file.exists(OUTPUT_PATHS))) {
  stop("存在同名文件，拒绝覆盖旧结果。")
}


# ================================================================
# 4. 读取数据
# ================================================================

dat <- readr::read_csv(
  INPUT_PATH,
  show_col_types = FALSE
)

names(dat) <- trimws(names(dat))

required_fields <- c(
  "Country",
  "Trajectory",
  "IL_status",
  "n_grid",
  "share_nonzero_cpi",
  "high_cpi_share"
)

missing_fields <- setdiff(
  required_fields,
  names(dat)
)

if (length(missing_fields) > 0) {
  stop(
    "缺少字段：",
    paste(missing_fields, collapse = ", ")
  )
}

if (nrow(dat) == 0) {
  stop("国家级CSV没有记录。")
}

cat("\n========== 原始输入 ==========\n")
cat("文件：", INPUT_PATH, "\n")
cat("记录数量：", nrow(dat), "\n")


# ================================================================
# 5. 数据标准化
# ================================================================

trajectory_map <- c(
  "recurrent_hot" = "Recurrent hot",
  "recurrent_cold" = "Recurrent cold",
  "longterm_cold" = "Long-term cold",
  "no_clear" = "No clear pattern"
)

land_map <- c(
  "IL" = "IPL",
  "Non-IL" = "Other lands"
)

dat <- dat %>%
  dplyr::mutate(
    Country = toupper(
      trimws(as.character(Country))
    ),
    
    Trajectory = trimws(
      as.character(Trajectory)
    ),
    
    IL_status = trimws(
      as.character(IL_status)
    ),
    
    n_grid = suppressWarnings(
      as.numeric(n_grid)
    ),
    
    share_nonzero_cpi = suppressWarnings(
      as.numeric(share_nonzero_cpi)
    ),
    
    high_cpi_share = suppressWarnings(
      as.numeric(high_cpi_share)
    )
  )

unknown_trajectory <- setdiff(
  unique(dat$Trajectory),
  names(trajectory_map)
)

unknown_land <- setdiff(
  unique(dat$IL_status),
  names(land_map)
)

if (length(unknown_trajectory) > 0) {
  stop(
    "未知轨迹类型：",
    paste(unknown_trajectory, collapse = ", ")
  )
}

if (length(unknown_land) > 0) {
  stop(
    "未知土地类型：",
    paste(unknown_land, collapse = ", ")
  )
}

dat$Trajectory_label <- unname(
  trajectory_map[dat$Trajectory]
)

dat$Land <- unname(
  land_map[dat$IL_status]
)


# ================================================================
# 6. 数据质量检查
# ================================================================

if (any(
  is.na(dat$Country) |
  dat$Country == ""
)) {
  stop("存在空国家代码。")
}

if (any(
  is.na(dat$n_grid) |
  !is.finite(dat$n_grid) |
  dat$n_grid <= 0
)) {
  stop("n_grid存在无效值。")
}

for (field in c(
  "share_nonzero_cpi",
  "high_cpi_share"
)) {
  
  x <- dat[[field]]
  
  invalid <- !is.na(x) & (
    !is.finite(x) |
      x < 0 |
      x > 1
  )
  
  if (any(invalid)) {
    stop(
      field,
      "存在超出0–1范围的数值。"
    )
  }
}

both_valid <- !is.na(
  dat$share_nonzero_cpi
) & !is.na(
  dat$high_cpi_share
)

if (any(
  dat$high_cpi_share[both_valid] >
  dat$share_nonzero_cpi[both_valid] + 1e-10
)) {
  stop(
    "High CPI比例高于CPI > 0比例，请核对数据。"
  )
}

duplicate_qc <- dat %>%
  dplyr::count(
    Country,
    Trajectory,
    Land,
    name = "n_records"
  ) %>%
  dplyr::filter(
    n_records > 1
  )

if (nrow(duplicate_qc) > 0) {
  print(duplicate_qc)
  stop("存在重复国家-轨迹-土地类型记录。")
}


# ================================================================
# 7. 整理双指标长表
# ================================================================

plot_long <- dplyr::bind_rows(
  
  dat %>%
    dplyr::transmute(
      Country,
      Trajectory_label,
      Land,
      Metric = "CPI > 0",
      value = share_nonzero_cpi
    ),
  
  dat %>%
    dplyr::transmute(
      Country,
      Trajectory_label,
      Land,
      Metric = "High CPI",
      value = high_cpi_share
    )
  
) %>%
  dplyr::filter(
    !is.na(value),
    is.finite(value)
  ) %>%
  dplyr::mutate(
    value_pct = value * 100,
    
    Trajectory_label = factor(
      Trajectory_label,
      levels = TRAJ_LEVELS
    ),
    
    Land = factor(
      Land,
      levels = LAND_LEVELS
    ),
    
    Metric = factor(
      Metric,
      levels = METRIC_LEVELS
    )
  )

if (nrow(plot_long) == 0) {
  stop("没有有效绘图数据。")
}


# ================================================================
# 8. 国家点的横向位置
# ================================================================

POSITION_OFFSET <- 0.18

plot_long <- plot_long %>%
  dplyr::mutate(
    traj_id = as.numeric(
      Trajectory_label
    ),
    
    x_pos = dplyr::case_when(
      Land == "IPL" ~
        traj_id - POSITION_OFFSET,
      
      Land == "Other lands" ~
        traj_id + POSITION_OFFSET
    )
  )


# ================================================================
# 9. 国家配对线
# ================================================================

pair_df <- plot_long %>%
  dplyr::select(
    Metric,
    Country,
    Trajectory_label,
    Land,
    value_pct,
    x_pos
  ) %>%
  tidyr::pivot_wider(
    id_cols = c(
      Metric,
      Country,
      Trajectory_label
    ),
    names_from = Land,
    values_from = c(
      value_pct,
      x_pos
    )
  ) %>%
  dplyr::filter(
    !is.na(value_pct_IPL),
    !is.na(`value_pct_Other lands`)
  ) %>%
  dplyr::transmute(
    Metric,
    Country,
    Trajectory_label,
    
    x_ipl = x_pos_IPL,
    x_other = `x_pos_Other lands`,
    
    y_ipl = value_pct_IPL,
    y_other = `value_pct_Other lands`
  )

cat(
  "\n国家配对线数量：",
  nrow(pair_df),
  "\n"
)


# ================================================================
# 10. 国家等权均值与95%CI
# ================================================================

summary_point <- plot_long %>%
  dplyr::group_by(
    Metric,
    Trajectory_label,
    Land
  ) %>%
  dplyr::summarise(
    n_country = dplyr::n_distinct(
      Country
    ),
    
    mean_value = mean(
      value_pct
    ),
    
    sd_value = stats::sd(
      value_pct
    ),
    
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    se_value = dplyr::if_else(
      n_country > 1,
      sd_value / sqrt(n_country),
      0
    ),
    
    ci_low = pmax(
      0,
      mean_value - 1.96 * se_value
    ),
    
    ci_high = pmin(
      100,
      mean_value + 1.96 * se_value
    ),
    
    x_pos = dplyr::case_when(
      Land == "IPL" ~
        as.numeric(Trajectory_label) -
        POSITION_OFFSET,
      
      Land == "Other lands" ~
        as.numeric(Trajectory_label) +
        POSITION_OFFSET
    )
  )


# ================================================================
# 11. 箱线图统计
# ================================================================

calc_box_stats <- function(x) {
  
  b <- grDevices::boxplot.stats(
    x,
    coef = 1.5,
    do.conf = FALSE,
    do.out = TRUE
  )
  
  data.frame(
    n_country = length(x),
    minimum = min(x),
    lower_whisker = b$stats[1],
    lower_hinge = b$stats[2],
    median = b$stats[3],
    upper_hinge = b$stats[4],
    upper_whisker = b$stats[5],
    maximum = max(x),
    n_outliers = length(b$out)
  )
}

box_stats <- plot_long %>%
  dplyr::group_by(
    Metric,
    Trajectory_label,
    Land
  ) %>%
  dplyr::group_modify(
    ~ calc_box_stats(.x$value_pct)
  ) %>%
  dplyr::ungroup()


# ================================================================
# 12. 保存统计CSV
# ================================================================

readr::write_excel_csv(
  plot_long,
  DATA_PATH
)

stats_output <- dplyr::left_join(
  box_stats,
  
  summary_point %>%
    dplyr::select(
      Metric,
      Trajectory_label,
      Land,
      mean_value,
      ci_low,
      ci_high
    ),
  
  by = c(
    "Metric",
    "Trajectory_label",
    "Land"
  )
)

readr::write_excel_csv(
  stats_output,
  STAT_PATH
)


# ================================================================
# 13. 统一主题
# ================================================================

theme_common <- function() {
  
  ggplot2::theme_bw(
    base_family = FONT_FAMILY,
    base_size = 10
  ) +
    
    ggplot2::theme(
      panel.background =
        ggplot2::element_rect(
          fill = "white",
          color = NA
        ),
      
      plot.background =
        ggplot2::element_rect(
          fill = "white",
          color = NA
        ),
      
      panel.border =
        ggplot2::element_rect(
          fill = NA,
          color = "#C9C9C9",
          linewidth = 0.45
        ),
      
      panel.grid.minor =
        ggplot2::element_blank(),
      
      plot.title =
        ggplot2::element_text(
          color = "black",
          face = "bold",
          size = 10
        ),
      
      axis.text =
        ggplot2::element_text(
          color = COL_AXIS,
          size = 9
        ),
      
      axis.title =
        ggplot2::element_text(
          color = COL_AXIS,
          size = 10
        ),
      
      axis.ticks =
        ggplot2::element_line(
          color = COL_AXIS,
          linewidth = 0.45
        ),
      
      legend.position = "none",
      
      plot.margin =
        ggplot2::margin(
          4, 6, 4, 6,
          unit = "mm"
        )
    )
}


# ================================================================
# 14. 国家配对点线图
#
# 左列，不变
# ================================================================

make_point_panel <- function(metric_name) {
  
  raw_now <- plot_long %>%
    dplyr::filter(
      Metric == metric_name
    )
  
  pair_now <- pair_df %>%
    dplyr::filter(
      Metric == metric_name
    )
  
  sum_now <- summary_point %>%
    dplyr::filter(
      Metric == metric_name
    )
  
  ggplot2::ggplot() +
    
    # 国家配对线
    ggplot2::geom_segment(
      data = pair_now,
      ggplot2::aes(
        x = x_ipl,
        xend = x_other,
        y = y_ipl,
        yend = y_other
      ),
      color = COL_SEGMENT,
      linewidth = 0.5,
      alpha = 0.9
    ) +
    
    # 国家小圆点
    ggplot2::geom_point(
      data = raw_now,
      ggplot2::aes(
        x = x_pos,
        y = value_pct,
        fill = Land,
        colour = Land
      ),
      shape = 21,
      size = 1.8,
      stroke = 0.35,
      alpha = 0.65
    ) +
    
    # 均值95%CI
    ggplot2::geom_errorbar(
      data = sum_now,
      ggplot2::aes(
        x = x_pos,
        ymin = ci_low,
        ymax = ci_high,
        colour = Land
      ),
      width = 0.08,
      linewidth = 0.8
    ) +
    
    # 均值大圆点
    ggplot2::geom_point(
      data = sum_now,
      ggplot2::aes(
        x = x_pos,
        y = mean_value,
        fill = Land,
        colour = Land
      ),
      shape = 21,
      size = 3.1,
      stroke = 0.9
    ) +
    
    ggplot2::scale_fill_manual(
      values = FILL_COLORS,
      breaks = LAND_LEVELS,
      guide = "none"
    ) +
    
    ggplot2::scale_colour_manual(
      values = LINE_COLORS,
      breaks = LAND_LEVELS,
      guide = "none"
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = 1:4,
      labels = TRAJ_LEVELS,
      limits = c(0.45, 4.55),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.02)
      )
    ) +
    
    ggplot2::scale_y_continuous(
      breaks = seq(0, 100, 25),
      labels = function(x) {
        paste0(x, "%")
      },
      expand = c(0, 0)
    ) +
    
    ggplot2::coord_cartesian(
      ylim = c(-2, 102)
    ) +
    
    ggplot2::labs(
      title = metric_name,
      x = NULL,
      y = "Spatial co-occurrence (%)"
    ) +
    
    theme_common() +
    
    ggplot2::theme(
      panel.grid.major.y =
        ggplot2::element_line(
          color = COL_GRID,
          linewidth = 0.35
        ),
      
      panel.grid.major.x =
        ggplot2::element_blank()
    )
}


# ================================================================
# 15. 竖向箱线图
#
# 本次唯一修改的绘图函数
#
# X轴：四种轨迹
# Y轴：Spatial co-occurrence (%)
#
# IPL左，Other lands右
# ================================================================

make_box_panel <- function(metric_name) {
  
  dat_now <- plot_long %>%
    dplyr::filter(
      Metric == metric_name
    ) %>%
    dplyr::mutate(
      Land = factor(
        as.character(Land),
        levels = LAND_LEVELS
      ),
      
      Trajectory_label = factor(
        as.character(Trajectory_label),
        levels = TRAJ_LEVELS
      )
    )
  
  ggplot2::ggplot(
    dat_now,
    ggplot2::aes(
      x = Trajectory_label,
      y = value_pct,
      fill = Land,
      colour = Land,
      group = interaction(
        Trajectory_label,
        Land
      )
    )
  ) +
    
    # 竖向箱线图
    ggplot2::geom_boxplot(
      position = ggplot2::position_dodge2(
        width = 0.92,
        preserve = "single",
        reverse = FALSE
      ),
      
      width = 0.28,
      linewidth = 0.70,
      coef = 1.5,
      outlier.shape = 16,
      outlier.size = 1.8,
      outlier.alpha = 0.85,
      fatten = 1.5,
      show.legend = FALSE
    ) +
    
    ggplot2::scale_fill_manual(
      values = FILL_COLORS,
      guide = "none"
    ) +
    
    ggplot2::scale_colour_manual(
      values = LINE_COLORS,
      guide = "none"
    ) +
    
    ggplot2::scale_x_discrete(
      limits = TRAJ_LEVELS,
      drop = FALSE
    ) +
    
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 25),
      labels = function(x) {
        paste0(x, "%")
      },
      expand = ggplot2::expansion(
        mult = c(0.01, 0.02)
      )
    ) +
    
    # 不再使用coord_flip()
    
    ggplot2::labs(
      title = metric_name,
      x = NULL,
      y = "Spatial co-occurrence (%)"
    ) +
    
    theme_common() +
    
    ggplot2::theme(
      panel.grid.major.y =
        ggplot2::element_line(
          color = COL_GRID,
          linewidth = 0.35
        ),
      
      panel.grid.major.x =
        ggplot2::element_blank()
    )
}


# ================================================================
# 16. 共用矩形图例
# 保持不变
# ================================================================

legend_df <- data.frame(
  xmin = c(3.5, 5.8),
  xmax = c(3.85, 6.15),
  ymin = c(0.30, 0.30),
  ymax = c(0.70, 0.70),
  
  Land = c(
    "IPL",
    "Other lands"
  ),
  
  label = c(
    "IPL",
    "Other lands"
  ),
  
  label_x = c(
    4.00,
    6.30
  )
)

p_legend <- ggplot2::ggplot() +
  
  ggplot2::geom_rect(
    data = legend_df,
    ggplot2::aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = Land,
      colour = Land
    ),
    linewidth = 0.8
  ) +
  
  ggplot2::geom_text(
    data = legend_df,
    ggplot2::aes(
      x = label_x,
      y = 0.5,
      label = label
    ),
    hjust = 0,
    size = 4,
    family = FONT_FAMILY,
    color = "black"
  ) +
  
  ggplot2::scale_fill_manual(
    values = FILL_COLORS,
    guide = "none"
  ) +
  
  ggplot2::scale_colour_manual(
    values = LINE_COLORS,
    guide = "none"
  ) +
  
  ggplot2::coord_cartesian(
    xlim = c(3, 8.7),
    ylim = c(0, 1),
    expand = FALSE
  ) +
  
  ggplot2::theme_void(
    base_family = FONT_FAMILY
  ) +
  
  ggplot2::theme(
    plot.background =
      ggplot2::element_rect(
        fill = "white",
        color = NA
      ),
    
    plot.margin =
      ggplot2::margin(
        0, 0, 0, 0,
        unit = "mm"
      )
  )


# ================================================================
# 17. 生成四个子图
# ================================================================

p_point_high <- make_point_panel(
  "High CPI"
)

p_box_high <- make_box_panel(
  "High CPI"
)

p_point_nonzero <- make_point_panel(
  "CPI > 0"
)

p_box_nonzero <- make_box_panel(
  "CPI > 0"
)


# ================================================================
# 18. 合并2×2
# 不使用&运算符
# ================================================================

top_row <- patchwork::wrap_plots(
  p_point_high,
  p_box_high,
  ncol = 2,
  widths = c(1.55, 1)
)

bottom_row <- patchwork::wrap_plots(
  p_point_nonzero,
  p_box_nonzero,
  ncol = 2,
  widths = c(1.55, 1)
)

p_final <- patchwork::wrap_plots(
  p_legend,
  top_row,
  bottom_row,
  ncol = 1,
  heights = c(0.12, 1, 1)
)

print(p_final)


# ================================================================
# 19. 保存PNG
# ================================================================

ggplot2::ggsave(
  filename = PNG_PATH,
  plot = p_final,
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  dpi = DPI,
  bg = "white"
)


# ================================================================
# 20. 保存矢量PDF
# ================================================================

if (capabilities("cairo")) {
  
  grDevices::cairo_pdf(
    filename = PDF_PATH,
    width = FIG_WIDTH,
    height = FIG_HEIGHT,
    family = FONT_FAMILY
  )
  
} else {
  
  grDevices::pdf(
    file = PDF_PATH,
    width = FIG_WIDTH,
    height = FIG_HEIGHT,
    family = "Helvetica",
    useDingbats = FALSE
  )
}

print(p_final)

grDevices::dev.off()


# ================================================================
# 21. 输出文件检查
# ================================================================

for (f in OUTPUT_PATHS) {
  
  if (
    !file.exists(f) ||
    is.na(file.info(f)$size) ||
    file.info(f)$size <= 0
  ) {
    stop("输出文件无效：", f)
  }
}


# ================================================================
# 22. 结果汇总
# ================================================================

cat("\n")
cat("====================================================\n")
cat("CPI空间共现点线图 + 竖向箱线图 合并完成\n")
cat("====================================================\n")

cat("\n版本号：", VERSION, "\n")

cat("\n输入：\n")
cat(INPUT_PATH, "\n")

cat("\n输出目录：\n")
cat(OUT_DIR, "\n")

cat("\nPDF：\n")
cat(PDF_PATH, "\n")

cat("\nPNG：\n")
cat(PNG_PATH, "\n")

cat("\n绘图数据：\n")
cat(DATA_PATH, "\n")

cat("\n统计CSV：\n")
cat(STAT_PATH, "\n")

cat("\n布局：\n")
cat("上排：High CPI\n")
cat("下排：CPI > 0\n")
cat("左列：国家配对点线图\n")
cat("右列：竖向箱线图\n")
cat("两列横坐标：四种植树轨迹\n")
cat("两列纵坐标：Spatial co-occurrence (%)\n")
cat("IPL在左，Other lands在右\n")
cat("坐标轴：全部黑色\n")


# ================================================================
# 23. 自动打开PDF
# ================================================================

if (.Platform$OS.type == "windows") {
  
  shell.exec(
    normalizePath(
      PDF_PATH,
      winslash = "\\",
      mustWork = TRUE
    )
  )
}

cat("\n全部结束。\n")
