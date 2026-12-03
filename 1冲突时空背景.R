# ============================================================
# 1_冲突时空背景_20261017
# 生成：
# 1) 大洲轮廓底图（拆 North America / South America）
# 2) km2 曲线（3年中心滑动平均，透明底）
# 3) 百分比曲线（3年中心滑动平均，透明底）
# 4) CPI 强度双柱图（Global vs 各洲，透明底）
# ============================================================

library(sf)
library(terra)
library(dplyr)
library(ggplot2)
library(readr)
library(scales)
library(rnaturalearth)
library(countrycode)
library(stringr)

sf_use_s2(FALSE)

# ------------------------------------------------------------
# 0. 路径
# ------------------------------------------------------------

base_dir <- "D:/项目集/原住民土地上造林轨迹/中间数据/冲突补图绘制数据"
out_dir  <- "D:/项目集/原住民土地上造林轨迹/图像输出/1_冲突时空背景_20261017"

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# CPI：直接使用代码里已经算好的加权 total
cpi_path <- "D:/项目集/原住民土地上造林轨迹/中间数据/CPI_total_5km_moll.tif"
if (!file.exists(cpi_path)) stop("找不到：", cpi_path)

# ------------------------------------------------------------
# 1. 寻找年度原始结果（用于重新拆分北美/南美）
# ------------------------------------------------------------

global_dir <- file.path(base_dir, "SDPT_冲突年度联系_GLOBAL_except_CHN")
chn_dir1   <- file.path(base_dir, "SDPT_冲突年度联系_CHN_fixed")
chn_dir2   <- file.path(base_dir, "SDPT_冲突年度联系_CHN")

global_file <- file.path(global_dir, "GLOBAL_all_country_annual_except_CHN.csv")
if (!file.exists(global_file)) {
  stop("找不到全球年度文件：", global_file)
}

# 中国文件：优先 fixed
find_chn_file <- function(dir_path) {
  if (!dir.exists(dir_path)) return(character(0))
  files <- list.files(
    dir_path,
    pattern = "\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  files
}

chn_candidates <- c(find_chn_file(chn_dir1), find_chn_file(chn_dir2))

# 尽量优先包含 two / annual / 1984_2019 的文件
pick_chn <- chn_candidates[
  grepl("1984|2019|annual|two|scenario|share", basename(chn_candidates), ignore.case = TRUE)
]

if (length(pick_chn) == 0) {
  stop("未找到中国年度 CSV，请检查：", chn_dir1, " 或 ", chn_dir2)
}

# 优先 fixed 中最像年度总表的文件
pick_chn <- pick_chn[order(
  !grepl("fixed", pick_chn, ignore.case = TRUE),
  nchar(basename(pick_chn))
)]

chn_file <- pick_chn[1]

cat("使用全球年度文件：\n", global_file, "\n\n")
cat("使用中国年度文件：\n", chn_file, "\n\n")

# ------------------------------------------------------------
# 2. 读取并标准化年度表
# ------------------------------------------------------------

global_df <- read_csv(global_file, show_col_types = FALSE)
chn_df    <- read_csv(chn_file, show_col_types = FALSE)

cat("全球年度表列名：\n")
print(names(global_df))
cat("\n中国年度表列名：\n")
print(names(chn_df))

# 帮助函数：从若干候选列名中找真正存在的列
pick_col <- function(df, candidates, label) {
  hit <- candidates[candidates %in% names(df)]
  if (length(hit) == 0) {
    stop("找不到 ", label, " 列。当前列名为：\n",
         paste(names(df), collapse = ", "))
  }
  hit[1]
}

# 候选列名
iso_candidates <- c("ISO3", "iso3", "country_iso3", "country")
year_candidates <- c("year", "Year")
scenario_candidates <- c("scenario", "Scenario")
conflict_candidates <- c(
  "conflict_cumulative_planted_km2",
  "conflict_cumulative_area_km2",
  "conflict_area_km2",
  "conflict_km2"
)
total_candidates <- c(
  "total_cumulative_planted_km2",
  "total_cumulative_area_km2",
  "total_area_km2",
  "planted_cumulative_km2",
  "cumulative_planted_km2"
)

# 标准化函数
standardise_annual <- function(df, force_iso3 = NULL) {
  
  iso_col      <- if (is.null(force_iso3)) pick_col(df, iso_candidates, "ISO3") else NULL
  year_col     <- pick_col(df, year_candidates, "year")
  scenario_col <- pick_col(df, scenario_candidates, "scenario")
  conflict_col <- pick_col(df, conflict_candidates, "conflict cumulative km2")
  total_col    <- pick_col(df, total_candidates, "total cumulative km2")
  
  out <- df %>%
    transmute(
      ISO3 = if (is.null(force_iso3)) toupper(trimws(.data[[iso_col]])) else force_iso3,
      year = as.integer(.data[[year_col]]),
      scenario = as.character(.data[[scenario_col]]),
      conflict_km2 = as.numeric(.data[[conflict_col]]),
      total_km2 = as.numeric(.data[[total_col]])
    ) %>%
    filter(
      !is.na(year),
      year >= 1984,
      year <= 2019,
      scenario %in% c("Conservative", "Extended")
    )
  
  out
}

global_std <- standardise_annual(global_df)
chn_std    <- standardise_annual(chn_df, force_iso3 = "CHN")

# global 文件中如果意外包含 CHN，则去掉，避免重复
global_std <- global_std %>%
  filter(ISO3 != "CHN")

annual_all <- bind_rows(global_std, chn_std)

# 检查重复
dup_n <- annual_all %>%
  count(ISO3, year, scenario) %>%
  filter(n > 1) %>%
  nrow()

if (dup_n > 0) {
  stop("发现重复的 ISO3-year-scenario 记录，请先检查年度输入表。")
}

# ------------------------------------------------------------
# 3. 大洲分类（拆 North America / South America）
# ------------------------------------------------------------

annual_all <- annual_all %>%
  mutate(
    continent = countrycode(
      ISO3,
      origin = "iso3c",
      destination = "continent",
      warn = FALSE
    )
  )

# 处理 EU
annual_all$continent[annual_all$ISO3 == "EU"] <- "Europe"

# 仅保留要用的大洲
annual_all <- annual_all %>%
  filter(continent %in% c(
    "Africa",
    "Asia",
    "Europe",
    "Oceania",
    "North America",
    "South America"
  ))

regions <- c(
  "Global",
  "Africa",
  "Asia",
  "Europe",
  "Oceania",
  "North America",
  "South America"
)

# ------------------------------------------------------------
# 4. 计算每年每洲的 km2 和百分比
# ------------------------------------------------------------

# 大洲
by_cont <- annual_all %>%
  group_by(continent, scenario, year) %>%
  summarise(
    conflict_km2 = sum(conflict_km2, na.rm = TRUE),
    total_km2 = sum(total_km2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct = ifelse(total_km2 > 0, conflict_km2 / total_km2 * 100, NA_real_),
    region = continent
  ) %>%
  select(region, scenario, year, conflict_km2, total_km2, pct)

# Global
by_global <- annual_all %>%
  group_by(scenario, year) %>%
  summarise(
    conflict_km2 = sum(conflict_km2, na.rm = TRUE),
    total_km2 = sum(total_km2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct = ifelse(total_km2 > 0, conflict_km2 / total_km2 * 100, NA_real_),
    region = "Global"
  ) %>%
  select(region, scenario, year, conflict_km2, total_km2, pct)

annual_region <- bind_rows(by_global, by_cont)

# ------------------------------------------------------------
# 5. 3年中心滑动平均
# ------------------------------------------------------------

moving3 <- function(x) {
  n <- length(x)
  sapply(seq_len(n), function(i) {
    mean(x[max(1, i - 1):min(n, i + 1)], na.rm = TRUE)
  })
}

smooth_df <- annual_region %>%
  arrange(region, scenario, year) %>%
  group_by(region, scenario) %>%
  mutate(
    conflict_km2_s = moving3(conflict_km2),
    pct_s = moving3(pct)
  ) %>%
  ungroup()

# 整理成作图表
curve_data <- smooth_df %>%
  select(region, year, scenario, conflict_km2_s, pct_s) %>%
  tidyr::pivot_wider(
    names_from = scenario,
    values_from = c(conflict_km2_s, pct_s)
  ) %>%
  mutate(
    lower_km2_s  = pmin(conflict_km2_s_Conservative, conflict_km2_s_Extended, na.rm = TRUE),
    upper_km2_s  = pmax(conflict_km2_s_Conservative, conflict_km2_s_Extended, na.rm = TRUE),
    middle_km2_s = (conflict_km2_s_Conservative + conflict_km2_s_Extended) / 2,
    
    lower_pct_s  = pmin(pct_s_Conservative, pct_s_Extended, na.rm = TRUE),
    upper_pct_s  = pmax(pct_s_Conservative, pct_s_Extended, na.rm = TRUE),
    middle_pct_s = (pct_s_Conservative + pct_s_Extended) / 2
  ) %>%
  mutate(
    region = factor(region, levels = regions)
  )

# 保存汇总数据
write_csv(curve_data, file.path(out_dir, "curve_data_3yr_splitAmericas.csv"))

# ------------------------------------------------------------
# 6. 世界数据 -> 合并成大洲轮廓（拆 North / South America）
# ------------------------------------------------------------

world <- rnaturalearth::ne_countries(
  scale = "medium",
  returnclass = "sf"
)

continents <- world %>%
  mutate(
    cont6 = case_when(
      continent == "North America" ~ "North America",
      continent == "South America" ~ "South America",
      continent == "Africa"        ~ "Africa",
      continent == "Asia"          ~ "Asia",
      continent == "Europe"        ~ "Europe",
      continent == "Oceania"       ~ "Oceania",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(cont6)) %>%
  group_by(cont6) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

# ------------------------------------------------------------
# 7. 保存函数
# ------------------------------------------------------------

save_plot <- function(plot_obj, filename_stub, width, height, bg = "transparent") {
  ggsave(
    filename = file.path(out_dir, paste0(filename_stub, ".png")),
    plot = plot_obj,
    width = width,
    height = height,
    dpi = 300,
    bg = bg
  )
  ggsave(
    filename = file.path(out_dir, paste0(filename_stub, ".pdf")),
    plot = plot_obj,
    width = width,
    height = height,
    bg = bg
  )
}

safe_name <- function(x) {
  x %>%
    str_replace_all(" ", "_")
}

# ------------------------------------------------------------
# 8. 图1：大洲轮廓底图
#    黑边、内部纯白、不要国家界、透明底
# ------------------------------------------------------------

p_outline <- ggplot() +
  geom_sf(
    data = continents,
    fill = "white",
    color = "black",
    linewidth = 0.35
  ) +
  coord_sf(expand = FALSE) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background  = element_rect(fill = "transparent", color = NA)
  )

save_plot(
  p_outline,
  filename_stub = "map_continent_outline_splitAmericas",
  width = 12,
  height = 6.8,
  bg = "transparent"
)

# ------------------------------------------------------------
# 9. 曲线图函数（透明底）
# ------------------------------------------------------------

make_curve_plot <- function(dat, region_name, type = c("km2", "pct")) {
  
  type <- match.arg(type)
  
  x <- dat %>%
    filter(region == region_name)
  
  if (type == "km2") {
    x <- x %>%
      transmute(
        year = year,
        lower = lower_km2_s,
        upper = upper_km2_s,
        middle = middle_km2_s
      )
    
    y_scale <- scale_y_continuous(
      labels = scales::label_number(scale_cut = scales::cut_short_scale()),
      expand = expansion(mult = c(0, 0.06))
    )
    
  } else {
    x <- x %>%
      transmute(
        year = year,
        lower = lower_pct_s,
        upper = upper_pct_s,
        middle = middle_pct_s
      )
    
    y_scale <- scale_y_continuous(
      labels = function(v) paste0(round(v, 1), "%"),
      expand = expansion(mult = c(0, 0.06))
    )
  }
  
  ggplot(x, aes(x = year)) +
    geom_ribbon(
      aes(ymin = lower, ymax = upper),
      fill = "#B7A8D8",
      alpha = 0.45
    ) +
    geom_line(
      aes(y = middle),
      color = "#563184",
      linewidth = 0.70,
      lineend = "round"
    ) +
    scale_x_continuous(
      breaks = c(1985, 2000, 2019),
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    y_scale +
    labs(
      title = region_name,
      x = NULL,
      y = NULL
    ) +
    theme_classic(base_size = 9) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 11,
        hjust = 0.5,
        margin = margin(b = 2)
      ),
      axis.text = element_text(size = 7, color = "black"),
      axis.line = element_line(linewidth = 0.25),
      axis.ticks = element_line(linewidth = 0.20),
      panel.grid = element_blank(),
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background  = element_rect(fill = "transparent", color = NA),
      plot.margin = margin(2, 2, 2, 2)
    )
}

# ------------------------------------------------------------
# 10. 保存 km2 曲线
# ------------------------------------------------------------

for (rg in regions) {
  p <- make_curve_plot(curve_data, rg, type = "km2")
  save_plot(
    p,
    filename_stub = paste0("km2_", safe_name(rg)),
    width = 3.2,
    height = 2.1,
    bg = "transparent"
  )
}

# ------------------------------------------------------------
# 11. 保存 百分比 曲线
# ------------------------------------------------------------

for (rg in regions) {
  p <- make_curve_plot(curve_data, rg, type = "pct")
  save_plot(
    p,
    filename_stub = paste0("pct_", safe_name(rg)),
    width = 3.2,
    height = 2.1,
    bg = "transparent"
  )
}

# ------------------------------------------------------------
# 12. 读取 CPI_total_5km_moll.tif
#     计算：每个洲 CPI > 0 像元的平均值
# ------------------------------------------------------------

cpi <- terra::rast(cpi_path)[[1]]

# 投影到 CPI 栅格坐标系
continents_proj <- st_transform(continents, crs(cpi))

# Global：所有 >0 像元
global_vals <- terra::values(cpi, na.rm = TRUE)
global_vals <- global_vals[global_vals > 0]
global_mean <- mean(global_vals, na.rm = TRUE)

# 各洲：>0 像元平均值
cpi_summary <- lapply(seq_len(nrow(continents_proj)), function(i) {
  
  rg <- continents_proj$cont6[i]
  poly <- terra::vect(continents_proj[i, ])
  
  vals <- terra::extract(cpi, poly)[[2]]
  vals <- vals[!is.na(vals)]
  vals <- vals[vals > 0]
  
  data.frame(
    region = rg,
    global_mean = global_mean,
    region_mean = mean(vals, na.rm = TRUE)
  )
}) %>%
  bind_rows()

write_csv(
  cpi_summary,
  file.path(out_dir, "bar_cpi_mean_nonzero_splitAmericas.csv")
)

# ------------------------------------------------------------
# 13. 双柱图函数（修正版）
# ------------------------------------------------------------

make_bar_plot <- function(region_name) {
  
  row <- cpi_summary %>%
    filter(region == region_name)
  
  if (nrow(row) != 1) {
    stop("找不到唯一的大洲数据：", region_name)
  }
  
  # 单独创建两行数据，避免 transmute() 长度冲突
  x <- data.frame(
    group = factor(
      c("Global", region_name),
      levels = c("Global", region_name)
    ),
    value = c(
      row$global_mean[1],
      row$region_mean[1]
    )
  )
  
  ggplot(x, aes(x = group, y = value, fill = group)) +
    geom_col(width = 0.62) +
    scale_fill_manual(
      values = setNames(
        c("#BFBFBF", "#7A5AA6"),
        c("Global", region_name)
      )
    ) +
    scale_y_continuous(
      limits = c(0, NA),
      expand = expansion(mult = c(0, 0.08))
    ) +
    labs(
      title = region_name,
      x = NULL,
      y = NULL
    ) +
    theme_classic(base_size = 9) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 11,
        hjust = 0.5,
        margin = margin(b = 2)
      ),
      legend.position = "none",
      axis.text.x = element_text(size = 7, color = "black"),
      axis.text.y = element_text(size = 7, color = "black"),
      axis.line = element_line(linewidth = 0.25),
      axis.ticks = element_line(linewidth = 0.20),
      panel.background = element_rect(
        fill = "transparent",
        color = NA
      ),
      plot.background = element_rect(
        fill = "transparent",
        color = NA
      ),
      plot.margin = margin(2, 2, 2, 2)
    )
}
# ------------------------------------------------------------
# 14. 保存 双柱图
# ------------------------------------------------------------

bar_regions <- c(
  "Africa",
  "Asia",
  "Europe",
  "Oceania",
  "North America",
  "South America"
)

for (rg in bar_regions) {
  p <- make_bar_plot(rg)
  save_plot(
    p,
    filename_stub = paste0("bar_", safe_name(rg)),
    width = 1.95,
    height = 2.2,
    bg = "transparent"
  )
}

# ------------------------------------------------------------
# 15. 完成提示
# ------------------------------------------------------------

cat("\n全部完成。\n")
cat("输出文件夹：\n", out_dir, "\n\n")

cat("主要输出文件：\n")
cat("- map_continent_outline_splitAmericas\n")
cat("- km2_Global / km2_Africa / km2_Asia / km2_Europe / km2_Oceania / km2_North_America / km2_South_America\n")
cat("- pct_Global / pct_Africa / pct_Asia / pct_Europe / pct_Oceania / pct_North_America / pct_South_America\n")
cat("- bar_Africa / bar_Asia / bar_Europe / bar_Oceania / bar_North_America / bar_South_America\n")
cat("- curve_data_3yr_splitAmericas.csv\n")
cat("- bar_cpi_mean_nonzero_splitAmericas.csv\n")