# ============================================================
# 图3a 第5版：全球及五大洲原始年度冲突趋势
# ============================================================
#
# 本版要求：
# 1. 使用原始年度比例（不做5年中心时间窗）
# 2. 0值要画
# 3. 不做任何人为加工，不做样条、不做额外平滑
# 4. Asia = 棕色
# 5. South America = 浅蓝色
# 6. Global = 红棕色，且相对较细
# 7. 坐标轴x-y交点处不要出现多余延伸
# 8. 新文件名以5开头
#
# 数据：
# - 1984–2019
# - 116个研究单元
# - Conservative情景
# - 20260911历史大洲分类
#
# 输出：
# 5_图3a全球及五大洲原始年度冲突趋势_趋势图件_20261019.png
# 5_图3a全球及五大洲原始年度冲突趋势_矢量图件_20261019.pdf
# ============================================================

# ============================================================
# 1. 依赖
# ============================================================

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("请先安装 ggplot2：install.packages('ggplot2')")
}

library(ggplot2)

# ============================================================
# 2. 路径
# ============================================================

ROOT <- "D:/项目集/原住民土地上造林轨迹"

VERSION <- 5L
DATE_TAG <- "20261019"

input_data <- file.path(
  ROOT,
  "中间数据",
  "全球冲突年度整合结果",
  "全球冲突年度结果核查与合并",
  "1_全球造林冲突年度整合_数据结果_20261019.csv"
)

input_mapping <- file.path(
  ROOT,
  "处理数据process",
  "7_SDPT国家地区洲别映射_SDPT_Unit_Continent_Mapping_20260911.csv"
)

figure_dir <- file.path(
  ROOT,
  "图像输出",
  "图3a_全球及大洲冲突年度趋势"
)

if (!file.exists(input_data)) {
  stop("找不到年度冲突数据：\n", input_data)
}

if (!file.exists(input_mapping)) {
  stop("找不到大洲分类表：\n", input_mapping)
}

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(dir.exists(figure_dir))

# ============================================================
# 3. 读取数据
# ============================================================

d <- read.csv(
  input_data,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8"
)

mapping <- read.csv(
  input_mapping,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
)

names(d) <- trimws(names(d))
names(mapping) <- trimws(names(mapping))

required_data <- c(
  "iso3",
  "year",
  "total_km2",
  "conflict_km2",
  "conflict_pct"
)

required_mapping <- c(
  "iso3",
  "continent"
)

missing_data <- setdiff(required_data, names(d))
missing_mapping <- setdiff(required_mapping, names(mapping))

if (length(missing_data) > 0L) {
  stop(
    "年度数据缺少字段：",
    paste(missing_data, collapse = ", ")
  )
}

if (length(missing_mapping) > 0L) {
  stop(
    "大洲分类表缺少字段：",
    paste(missing_mapping, collapse = ", ")
  )
}

d$iso3 <- toupper(trimws(as.character(d$iso3)))
mapping$iso3 <- toupper(trimws(as.character(mapping$iso3)))
mapping$continent <- trimws(as.character(mapping$continent))

# ============================================================
# 4. 原始年度数据QC
# ============================================================

stopifnot(
  nrow(d) == 4176L,
  length(unique(d$iso3)) == 116L,
  !anyNA(d$iso3),
  !anyNA(d$year),
  !anyDuplicated(d[c("iso3", "year")]),
  setequal(unique(d$year), 1984:2019),
  all(table(d$iso3) == 36L),
  all(table(d$year) == 116L)
)

numeric_cols <- c(
  "year",
  "total_km2",
  "conflict_km2",
  "conflict_pct"
)

stopifnot(
  all(vapply(
    d[numeric_cols],
    is.numeric,
    logical(1)
  )),
  all(is.finite(d$total_km2)),
  all(is.finite(d$conflict_km2)),
  all(d$total_km2 >= 0),
  all(d$conflict_km2 >= 0),
  all(d$conflict_km2 <= d$total_km2 + 1e-7)
)

check_pct <- ifelse(
  d$total_km2 > 0,
  100 * d$conflict_km2 / d$total_km2,
  NA_real_
)

stopifnot(
  all(abs(check_pct - d$conflict_pct) <= 1e-5, na.rm = TRUE),
  identical(is.na(check_pct), is.na(d$conflict_pct))
)

cat("\n原始年度数据QC：PASS\n")

# ============================================================
# 5. 大洲分类QC
# ============================================================

continent_order <- c(
  "Africa",
  "Asia",
  "Europe",
  "North America",
  "South America",
  "Oceania"
)

expected_counts <- c(
  "Africa" = 45L,
  "Asia" = 35L,
  "Europe" = 2L,
  "North America" = 16L,
  "South America" = 12L,
  "Oceania" = 6L
)

stopifnot(
  nrow(mapping) == 116L,
  !anyNA(mapping$iso3),
  !anyNA(mapping$continent),
  !anyDuplicated(mapping$iso3),
  setequal(mapping$iso3, d$iso3),
  setequal(unique(mapping$continent), continent_order)
)

actual_counts <- table(
  factor(mapping$continent, levels = continent_order)
)

stopifnot(
  all(as.integer(actual_counts) == as.integer(expected_counts))
)

special_expected <- c(
  "EU" = "Europe",
  "RUS" = "Europe",
  "TUR" = "Asia",
  "CYP" = "Asia",
  "KAZ" = "Asia",
  "ARM" = "Asia",
  "AZE" = "Asia",
  "GLP" = "North America",
  "GUF" = "South America",
  "NCL" = "Oceania"
)

lookup <- setNames(mapping$continent, mapping$iso3)

stopifnot(
  identical(
    unname(lookup[names(special_expected)]),
    unname(special_expected)
  )
)

cat("\n历史大洲分类QC：PASS\n")
print(actual_counts)

# ============================================================
# 6. 匹配大洲
# ============================================================

d$continent <- mapping$continent[
  match(d$iso3, mapping$iso3)
]

stopifnot(!anyNA(d$continent))

# ============================================================
# 7. 汇总全球及各洲年度面积
# ============================================================

continent_annual <- aggregate(
  cbind(total_km2, conflict_km2) ~ continent + year,
  data = d,
  FUN = sum
)

global_annual <- aggregate(
  cbind(total_km2, conflict_km2) ~ year,
  data = d,
  FUN = sum
)

global_annual$continent <- "Global"

annual <- rbind(
  global_annual[
    ,
    c("continent", "year", "total_km2", "conflict_km2")
  ],
  continent_annual[
    ,
    c("continent", "year", "total_km2", "conflict_km2")
  ]
)

annual <- annual[
  order(annual$continent, annual$year),
]

rownames(annual) <- NULL

annual$conflict_pct <- ifelse(
  annual$total_km2 > 0,
  100 * annual$conflict_km2 / annual$total_km2,
  NA_real_
)

# ============================================================
# 8. 汇总QC
# ============================================================

stopifnot(
  nrow(annual) == 252L,
  all(table(annual$continent) == 36L),
  all(table(annual$year) == 7L),
  all(annual$total_km2 > 0),
  all(is.finite(annual$conflict_pct)),
  all(annual$conflict_pct >= 0),
  all(annual$conflict_pct <= 100 + 1e-7)
)

for (yr in 1984:2019) {
  
  z <- annual[annual$year == yr, ]
  
  g <- z[z$continent == "Global", ]
  c <- z[z$continent != "Global", ]
  
  tol_total <- max(1e-6, g$total_km2 * 1e-10)
  tol_conflict <- max(1e-6, g$conflict_km2 * 1e-10)
  
  stopifnot(
    abs(g$total_km2 - sum(c$total_km2)) <= tol_total,
    abs(g$conflict_km2 - sum(c$conflict_km2)) <= tol_conflict
  )
}

cat("全球及六大洲面积QC：PASS\n")

# ============================================================
# 9. 准备绘图数据
# ============================================================

# 画：Global + 五大洲
# 不画Oceania，但Global中仍包含Oceania

regions_plot <- c(
  "Global",
  "Africa",
  "Asia",
  "Europe",
  "North America",
  "South America"
)

plot_data <- annual[
  annual$continent %in% regions_plot,
]

plot_data$continent <- factor(
  plot_data$continent,
  levels = regions_plot
)

plot_data <- plot_data[
  order(plot_data$continent, plot_data$year),
]

rownames(plot_data) <- NULL

stopifnot(
  nrow(plot_data) == 216L,
  all(table(plot_data$continent) == 36L),
  all(is.finite(plot_data$conflict_pct))
)

# ============================================================
# 10. 配色
# ============================================================

# 用户要求：
# - Asia = 棕色
# - South America = 浅蓝色
# - Global = 红棕色（相对较细）

region_colors <- c(
  "Global" = "#B03A2E",
  "Africa" = "#6C3F78",
  "Asia" = "#9C5A22",
  "Europe" = "#6E8F3D",
  "North America" = "#1F4E79",
  "South America" = "#9BB9D9"
)

# ============================================================
# 11. 线型
# ============================================================

region_linetypes <- c(
  "Global" = "solid",
  "Africa" = "12",
  "Asia" = "solid",
  "Europe" = "A21111",
  "North America" = "32",
  "South America" = "42"
)

# ============================================================
# 12. 线宽
# ============================================================

# Global相对较细

region_widths <- c(
  "Global" = 0.60,
  "Africa" = 1.00,
  "Asia" = 1.10,
  "Europe" = 1.10,
  "North America" = 1.05,
  "South America" = 1.15
)

# ============================================================
# 13. 绘图
# ============================================================

# 不做任何人为加工
# 直接连接原始年度值
# 0值也画

p5 <- ggplot(
  plot_data,
  aes(
    x = year,
    y = conflict_pct,
    color = continent,
    linetype = continent,
    linewidth = continent,
    group = continent
  )
) +
  
  geom_line(
    lineend = "round",
    linejoin = "round",
    alpha = 1
  ) +
  
  scale_color_manual(
    values = region_colors,
    breaks = regions_plot,
    limits = regions_plot,
    drop = FALSE,
    name = NULL
  ) +
  
  scale_linetype_manual(
    values = region_linetypes,
    breaks = regions_plot,
    limits = regions_plot,
    drop = FALSE,
    name = NULL
  ) +
  
  scale_linewidth_manual(
    values = region_widths,
    breaks = regions_plot,
    limits = regions_plot,
    drop = FALSE,
    name = NULL
  ) +
  
  # x轴不在左端额外伸出
  scale_x_continuous(
    limits = c(1984, 2019),
    breaks = c(1984, 1990, 2000, 2010, 2019),
    expand = expansion(mult = c(0, 0))
  ) +
  
  # y轴从0起，不在底部额外伸出
  scale_y_continuous(
    limits = c(0, NA),
    labels = function(x) {
      paste0(format(x, trim = TRUE), "%")
    },
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  labs(
    x = "Year",
    y = "Conflict-associated replanted area (%)"
  ) +
  
  guides(
    color = guide_legend(
      ncol = 2,
      byrow = FALSE,
      keywidth = grid::unit(3.5, "lines"),
      keyheight = grid::unit(1.1, "lines")
    )
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    axis.text = element_text(
      size = 10,
      color = "black"
    ),
    axis.title = element_text(
      size = 12,
      color = "black"
    ),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(
      size = 10,
      color = "black"
    ),
    legend.key.width = grid::unit(3.5, "lines"),
    legend.key.height = grid::unit(1.1, "lines"),
    legend.spacing.x = grid::unit(0.8, "lines"),
    plot.margin = margin(8, 12, 8, 8)
  )

print(p5)

# ============================================================
# 14. 文件命名
# ============================================================

description <- "图3a全球及五大洲原始年度冲突趋势"

png_file <- file.path(
  figure_dir,
  paste0(
    VERSION, "_",
    description, "_趋势图件_",
    DATE_TAG,
    ".png"
  )
)

pdf_file <- file.path(
  figure_dir,
  paste0(
    VERSION, "_",
    description, "_矢量图件_",
    DATE_TAG,
    ".pdf"
  )
)

# ============================================================
# 15. 保存
# ============================================================

if (any(file.exists(c(png_file, pdf_file)))) {
  stop(
    "第5版文件已存在，请先检查或删除后再运行：\n",
    png_file, "\n", pdf_file
  )
}

ggsave(
  filename = png_file,
  plot = p5,
  width = 10,
  height = 5.5,
  units = "in",
  dpi = 600,
  bg = "white"
)

ggsave(
  filename = pdf_file,
  plot = p5,
  width = 10,
  height = 5.5,
  units = "in",
  device = grDevices::cairo_pdf,
  bg = "white"
)

# ============================================================
# 16. 输出QC
# ============================================================

stopifnot(
  file.exists(png_file),
  file.exists(pdf_file),
  file.info(png_file)$size > 0,
  file.info(pdf_file)$size > 0,
  nrow(plot_data) == 216L,
  all(table(plot_data$continent) == 36L),
  !("Oceania" %in% regions_plot)
)

cat("\n========================================\n")
cat("图3a 第5版完成\n")
cat("========================================\n")
cat("类型：原始年度比例\n")
cat("0值：绘制\n")
cat("平滑/样条：无\n")
cat("Global：红棕色，较细\n")
cat("Asia：棕色\n")
cat("South America：浅蓝色\n")
cat("坐标轴交点：无额外延伸\n")
cat("QC：PASS\n")

cat("\nPNG：\n", png_file, "\n")
cat("\nPDF：\n", pdf_file, "\n")
cat("\n全部完成。\n")