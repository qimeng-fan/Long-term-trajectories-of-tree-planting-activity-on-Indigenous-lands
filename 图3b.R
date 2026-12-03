
# ================================================================
# Fig. 4b 全球国家平均 CPI 五分位地图及独立图例
# 完整版 | 20261021
#
# 本版仅输出：
#   1. 全球 CPI 五分位地图 PDF + PNG
#   2. 独立五分位图例 PDF + PNG
#   3. 国家平均 CPI 与五分位统计 CSV
#   4. 质量检查 CSV
#
# 不生成大洲圆圈和全球标识
#
# 科学计算保持原方案：
#   Mollweide 等面积投影
#   exactextractr 国家面积覆盖加权均值
#   保留 CPI=0，排除 NA
#   有复植的研究单元进入五分位
#   EU = Europe excluding Russia
#   GLP/GUF 合并到 EU
#
# 正确配色：
#   Q5 最高20% = #E02586 粉色
#   Q4          = #34BAC5
#   Q3          = #9FDAD8
#   Q2          = #A1CD3B
#   Q1 最低20% = #6CC165 绿色
#   No data     = #D3D0D3 灰色
#
# 地图：
#   EPSG:4326 / Plate Carrée
#   经度 -180~180
#   纬度 -60~85
#   国家细边界
#   无外框
#
# 图例：
#   >80%
#   (Very high)
#
#   60 to 80%
#   (High)
#
#   40 to 60%
#   (Moderate)
#
#   20 to 40%
#   (Low)
#
#   <20%
#   (Very low)
#
#   No data
#
# 文件命名：
#   版本号_中文描述_用途标签_YYYYMMDD.ext
#   自动递增版本
#   不覆盖历史文件
#   自动打开两个 PDF
# ================================================================


# ================================================================
# 0. 加载环境
# ================================================================

rm(list = ls())
gc()

packages <- c(
  "terra",
  "raster",
  "sf",
  "dplyr",
  "readr",
  "ggplot2",
  "exactextractr"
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
  library(terra)
  library(raster)
  library(sf)
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(exactextractr)
})

sf::sf_use_s2(FALSE)
options(stringsAsFactors = FALSE)


# ================================================================
# 1. 路径与参数
# ================================================================

ROOT <- "D:/项目集/原住民土地上造林轨迹"

CPI_CANDIDATES <- c(
  file.path(
    ROOT,
    "中间数据/CPI_total_5km_moll.tif"
  ),
  file.path(
    ROOT,
    "中间数据/cpi/CPI_total_5km_moll.tif"
  )
)

CPI_CANDIDATES <- CPI_CANDIDATES[
  file.exists(CPI_CANDIDATES)
]

if (length(CPI_CANDIDATES) == 0) {
  stop("找不到 CPI_total_5km_moll.tif")
}

CPI_PATH <- CPI_CANDIDATES[1]

WORLD_PATH <- file.path(
  ROOT,
  "原始数据raw",
  "正确中国国界线地图原始",
  "ne_10m_admin_0_countries_chn_moll_correct.shp"
)

STAT_PATH <- file.path(
  ROOT,
  "中间数据",
  "全球冲突年度整合结果",
  "全球冲突年度结果核查与合并",
  "1_全球各国冲突比例分布_统计结果_20261019.csv"
)

# 与原图保持同一输出文件夹
OUT_DIR <- file.path(
  ROOT,
  "图像输出",
  "全球冲突五分位地图与大洲统计"
)

dir.create(
  OUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

DATE_TAG <- format(Sys.Date(), "%Y%m%d")

FONT_FAMILY <- "Arial"

# 地图尺寸
MAP_WIDTH <- 14
MAP_HEIGHT <- 6.6

# 图例尺寸
LEGEND_WIDTH <- 2.5
LEGEND_HEIGHT <- 4.0

DPI <- 600

LON_MIN <- -180
LON_MAX <- 180
LAT_MIN <- -60
LAT_MAX <- 85

BORDER_COLOR <- "#999999"
BORDER_WIDTH <- 0.12

SPECIAL_TO_EU <- c("GLP", "GUF")


# ================================================================
# 2. 正确颜色映射
#
# 高 CPI = 粉色
# 低 CPI = 绿色
#
# 地图、图例使用同一套颜色
# ================================================================

CPI_COLORS <- c(
  Q1 = "#6CC165",
  Q2 = "#A1CD3B",
  Q3 = "#9FDAD8",
  Q4 = "#34BAC5",
  Q5 = "#E02586"
)

NO_DATA_COLOR <- "#D3D0D3"

FILL_COLORS <- c(
  CPI_COLORS,
  "No data" = NO_DATA_COLOR
)

cat("\n========== 本版颜色 ==========\n")
print(FILL_COLORS)


# ================================================================
# 3. 文件版本管理
#
# 同类型文件独立递增版本号
# 原结果绝不覆盖
# ================================================================

get_next_version <- function(description) {
  
  existing <- list.files(
    OUT_DIR,
    full.names = FALSE
  )
  
  if (length(existing) == 0) {
    return(1L)
  }
  
  parts <- strsplit(
    existing,
    "_",
    fixed = TRUE
  )
  
  versions <- vapply(
    parts,
    function(x) {
      
      if (length(x) < 2) {
        return(NA_integer_)
      }
      
      if (!identical(x[2], description)) {
        return(NA_integer_)
      }
      
      suppressWarnings(
        as.integer(x[1])
      )
    },
    integer(1)
  )
  
  versions <- versions[
    !is.na(versions)
  ]
  
  if (length(versions) == 0) {
    return(1L)
  }
  
  max(versions) + 1L
}


make_file <- function(
    description,
    usage,
    ext,
    version
) {
  
  file.path(
    OUT_DIR,
    paste0(
      version, "_",
      description, "_",
      usage, "_",
      DATE_TAG, ".",
      ext
    )
  )
}


# 同一批次采用统一的新版本号
DESCRIPTIONS <- c(
  "全球冲突五分位地图",
  "全球冲突五分位完整图例",
  "全球国家平均CPI",
  "全球冲突五分位分组",
  "全球冲突地图质量检查",
  "全球冲突五分位并列值",
  "全球国家边界匹配"
)

VERSION <- max(
  vapply(
    DESCRIPTIONS,
    get_next_version,
    integer(1)
  )
)

cat("\n新版本号：", VERSION, "\n")


# ================================================================
# 4. 文件输出函数
# ================================================================

save_png_pdf <- function(
    plot,
    description,
    width,
    height
) {
  
  png_path <- make_file(
    description,
    "正式绘图",
    "png",
    VERSION
  )
  
  pdf_path <- make_file(
    description,
    "正式绘图",
    "pdf",
    VERSION
  )
  
  if (
    file.exists(png_path) ||
    file.exists(pdf_path)
  ) {
    stop(
      "禁止覆盖已有结果：\n",
      png_path,
      "\n",
      pdf_path
    )
  }
  
  # PNG
  ggplot2::ggsave(
    filename = png_path,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = DPI,
    bg = "white"
  )
  
  # 矢量 PDF
  if (capabilities("cairo")) {
    
    grDevices::cairo_pdf(
      filename = pdf_path,
      width = width,
      height = height,
      family = FONT_FAMILY
    )
    
  } else {
    
    grDevices::pdf(
      file = pdf_path,
      width = width,
      height = height,
      family = "Helvetica",
      useDingbats = FALSE
    )
  }
  
  print(plot)
  grDevices::dev.off()
  
  for (f in c(png_path, pdf_path)) {
    
    if (
      !file.exists(f) ||
      is.na(file.info(f)$size) ||
      file.info(f)$size <= 0
    ) {
      stop("输出文件不存在或为空：", f)
    }
  }
  
  cat("\n输出完成：", description, "\n")
  cat("PNG：", png_path, "\n")
  cat("PDF：", pdf_path, "\n")
  
  invisible(pdf_path)
}


save_csv <- function(
    data,
    description,
    usage = "统计结果"
) {
  
  path <- make_file(
    description,
    usage,
    "csv",
    VERSION
  )
  
  if (file.exists(path)) {
    stop("禁止覆盖已有 CSV：", path)
  }
  
  readr::write_excel_csv(
    data,
    path
  )
  
  if (
    !file.exists(path) ||
    file.info(path)$size <= 0
  ) {
    stop("CSV 输出无效：", path)
  }
  
  cat("保存统计：", path, "\n")
  
  invisible(path)
}


# ================================================================
# 5. 国家代码辅助函数
# ================================================================

get_codes <- function(
    df,
    i,
    fields
) {
  
  values <- unlist(
    df[i, fields, drop = FALSE],
    use.names = FALSE
  )
  
  values <- toupper(
    trimws(
      as.character(values)
    )
  )
  
  values[
    !is.na(values) &
      values != "" &
      values != "-99"
  ]
}


# ================================================================
# 6. 输入检查
# ================================================================

cat("\n========== 输入检查 ==========\n")

inputs <- c(
  CPI = CPI_PATH,
  Boundary = WORLD_PATH,
  Statistics = STAT_PATH
)

print(
  data.frame(
    Input = names(inputs),
    Path = unname(inputs),
    Exists = file.exists(inputs)
  )
)

if (!all(file.exists(inputs))) {
  stop("输入文件不完整，暂停计算。")
}


# ================================================================
# 7. 读取 CPI 栅格
# ================================================================

cat("\n========== CPI 栅格 ==========\n")

r_cpi <- terra::rast(
  CPI_PATH
)

if (terra::nlyr(r_cpi) != 1) {
  stop("CPI 栅格必须只有一个波段。")
}

if (terra::is.lonlat(r_cpi)) {
  stop("CPI 栅格不是预期的投影坐标系。")
}

r_cpi_extract <- raster::raster(
  CPI_PATH
)

cat(
  "栅格分辨率：",
  paste(
    terra::res(r_cpi),
    collapse = " × "
  ),
  "\n"
)


# ================================================================
# 8. 读取复植统计
# ================================================================

cat("\n========== 复植统计 ==========\n")

stat <- readr::read_csv(
  STAT_PATH,
  show_col_types = FALSE
)

names(stat) <- trimws(
  names(stat)
)

required_stat <- c(
  "ISO3",
  "scenario",
  "final_total_km2"
)

missing_fields <- setdiff(
  required_stat,
  names(stat)
)

if (length(missing_fields) > 0) {
  stop(
    "CSV 缺少字段：",
    paste(
      missing_fields,
      collapse = ", "
    )
  )
}

stat$ISO3 <- toupper(
  trimws(
    as.character(stat$ISO3)
  )
)

stat$scenario <- trimws(
  as.character(stat$scenario)
)

stat$final_total_km2 <- suppressWarnings(
  as.numeric(
    stat$final_total_km2
  )
)

stat <- stat[
  tolower(stat$scenario) == "conservative",
  ,
  drop = FALSE
]

if (nrow(stat) == 0) {
  stop("找不到 Conservative 情景。")
}

if (anyDuplicated(stat$ISO3)) {
  stop("国家统计存在重复 ISO3。")
}

if (any(
  is.na(stat$ISO3) |
  stat$ISO3 == ""
)) {
  stop("国家统计存在空 ISO3。")
}

if (any(
  !is.finite(stat$final_total_km2) |
  stat$final_total_km2 < 0
)) {
  stop("final_total_km2 存在无效值。")
}


# ================================================================
# 9. GLP/GUF 合并到 EU
# ================================================================

cat("\n========== 特殊地区 ==========\n")

stat$analysis_code <- stat$ISO3

stat$analysis_code[
  stat$ISO3 %in% SPECIAL_TO_EU
] <- "EU"

stat_units <- stat %>%
  dplyr::group_by(
    analysis_code
  ) %>%
  dplyr::summarise(
    has_replant = any(
      final_total_km2 > 0
    ),
    source_iso3 = paste(
      sort(unique(ISO3)),
      collapse = ";"
    ),
    .groups = "drop"
  )

cat(
  "归并后研究单元：",
  nrow(stat_units),
  "\n"
)


# ================================================================
# 10. 读取国家边界
# ================================================================

cat("\n========== 国家边界 ==========\n")

world <- sf::st_read(
  WORLD_PATH,
  quiet = TRUE
)

required_world <- c(
  "ISO_A3",
  "ADM0_A3",
  "CONTINENT"
)

if (!all(
  required_world %in% names(world)
)) {
  stop("国家边界缺少必要字段。")
}

name_candidates <- c(
  "ADMIN",
  "NAME",
  "NAME_EN",
  "NAME_LONG"
)

name_field <- name_candidates[
  name_candidates %in% names(world)
][1]

if (is.na(name_field)) {
  stop("找不到国家名称字段。")
}

code_fields <- intersect(
  c(
    "ISO_A3",
    "ADM0_A3",
    "GU_A3",
    "SU_A3",
    "BRK_A3",
    "SOV_A3"
  ),
  names(world)
)

world$country_name <- as.character(
  world[[name_field]]
)

world$continent <- as.character(
  world$CONTINENT
)

for (f in code_fields) {
  
  world[[f]] <- toupper(
    trimws(
      as.character(world[[f]])
    )
  )
}

world <- world[
  !world$continent %in% c(
    "Antarctica",
    "Seven seas (open ocean)"
  ),
  ,
  drop = FALSE
]

if (is.na(sf::st_crs(world))) {
  stop("国家边界缺少 CRS。")
}

world <- sf::st_make_valid(
  world
)

world <- sf::st_transform(
  world,
  crs = sf::st_crs(
    terra::crs(r_cpi)
  )
)

if (any(sf::st_is_empty(world))) {
  stop("国家边界包含空几何。")
}


# ================================================================
# 11. EU / GLP / GUF 空间匹配
# ================================================================

cat("\n========== EU 匹配 ==========\n")

expected_codes <- stat_units$analysis_code

world_attributes <- sf::st_drop_geometry(
  world
)

row_has_code <- function(i, target) {
  
  target %in% get_codes(
    world_attributes,
    i,
    code_fields
  )
}

is_russia <- vapply(
  seq_len(nrow(world)),
  function(i) {
    row_has_code(i, "RUS")
  },
  logical(1)
)

is_europe <- world$continent == "Europe"

is_europe[
  is.na(is_europe)
] <- FALSE

is_eu <- is_europe & !is_russia

name_search_fields <- intersect(
  c(
    "ADMIN",
    "NAME",
    "NAME_EN",
    "NAME_LONG",
    "GEOUNIT",
    "SUBUNIT"
  ),
  names(world)
)

name_df <- world_attributes[
  ,
  name_search_fields,
  drop = FALSE
]

territory_text <- apply(
  name_df,
  1,
  function(x) {
    paste(
      as.character(x),
      collapse = " | "
    )
  }
)

is_glp <- grepl(
  "Guadeloupe",
  territory_text,
  ignore.case = TRUE
)

is_guf <- grepl(
  "French Guiana|Guyane",
  territory_text,
  ignore.case = TRUE
)

for (i in seq_len(nrow(world))) {
  
  if (row_has_code(i, "GLP")) {
    is_glp[i] <- TRUE
  }
  
  if (row_has_code(i, "GUF")) {
    is_guf[i] <- TRUE
  }
}

is_eu <- is_eu | is_glp | is_guf

special_qc <- data.frame(
  ISO3 = c("GLP", "GUF"),
  merged_unit = "EU",
  statistic_found = c(
    "GLP" %in% stat$ISO3,
    "GUF" %in% stat$ISO3
  ),
  boundary_found = c(
    any(is_glp),
    any(is_guf)
  )
)

print(special_qc)


# ================================================================
# 12. 分配研究单元代码
# ================================================================

choose_unit_code <- function(i) {
  
  if (is_eu[i]) {
    return("EU")
  }
  
  candidates <- get_codes(
    world_attributes,
    i,
    code_fields
  )
  
  if (length(candidates) == 0) {
    return(
      paste0("UNMATCHED_", i)
    )
  }
  
  matched <- candidates[
    candidates %in% expected_codes
  ]
  
  if (length(matched) > 0) {
    return(matched[1])
  }
  
  candidates[1]
}

world$unit_code <- vapply(
  seq_len(nrow(world)),
  choose_unit_code,
  character(1)
)

world$unit_code[is_eu] <- "EU"

# 保留国家细边界
world_borders <- world

# 合并为实际研究单元
units_sf <- world %>%
  dplyr::group_by(
    unit_code
  ) %>%
  dplyr::summarise(
    unit_name = dplyr::first(
      country_name
    ),
    .groups = "drop"
  ) %>%
  sf::st_make_valid()

units_sf$unit_name[
  units_sf$unit_code == "EU"
] <- "Europe excluding Russia"

cat(
  "地图研究单元：",
  nrow(units_sf),
  "\n"
)


# ================================================================
# 13. 国家边界匹配 QC
# ================================================================

cat("\n========== 边界 QC ==========\n")

match_qc <- stat_units %>%
  dplyr::mutate(
    boundary_found = (
      analysis_code %in%
        units_sf$unit_code
    )
  )

missing_planted <- match_qc %>%
  dplyr::filter(
    has_replant,
    !boundary_found
  )

save_csv(
  match_qc,
  "全球国家边界匹配",
  "检查结果"
)

if (nrow(missing_planted) > 0) {
  
  print(missing_planted)
  
  stop(
    "有复植研究单元缺少边界，",
    "已保存检查表。"
  )
}


# ================================================================
# 14. CPI 平均值
#
# 保留零值
# 排除 NA
# 在 Mollweide 中计算
# ================================================================

cat("\n========== 提取国家平均 CPI ==========\n")

mean_cpi_vec <- exactextractr::exact_extract(
  r_cpi_extract,
  units_sf,
  fun = "mean",
  progress = TRUE
)

mean_cpi_vec <- as.numeric(
  mean_cpi_vec
)

if (
  length(mean_cpi_vec) !=
  nrow(units_sf)
) {
  stop("CPI 提取数量不一致。")
}

if (any(
  !is.finite(mean_cpi_vec) &
  !is.na(mean_cpi_vec)
)) {
  stop("CPI 均值出现无效数值。")
}

cpi_stats <- data.frame(
  unit_code = units_sf$unit_code,
  mean_cpi = mean_cpi_vec
)


# ================================================================
# 15. 合并 CPI 和复植状态
# ================================================================

cat("\n========== 合并统计 ==========\n")

plot_sf <- units_sf %>%
  dplyr::left_join(
    cpi_stats,
    by = "unit_code"
  ) %>%
  dplyr::left_join(
    stat_units,
    by = c(
      "unit_code" = "analysis_code"
    )
  )

plot_sf$plot_status <- dplyr::case_when(
  
  is.na(plot_sf$has_replant) ~ "No data",
  
  plot_sf$has_replant == FALSE ~ "No planting",
  
  plot_sf$has_replant == TRUE &
    is.na(plot_sf$mean_cpi) ~ "No data",
  
  plot_sf$has_replant == TRUE &
    is.finite(plot_sf$mean_cpi) ~ "Ranked",
  
  TRUE ~ "No data"
)

print(
  table(plot_sf$plot_status)
)


# ================================================================
# 16. 五分位排名
#
# 从低到高：
#
# Q1 = 最低20% = 绿色
# Q2 = 20-40%
# Q3 = 40-60%
# Q4 = 60-80%
# Q5 = 最高20% = 粉色
#
# 沿用原始 ntile 方法
# ================================================================

cat("\n========== 五分位排名 ==========\n")

rank_df <- plot_sf %>%
  sf::st_drop_geometry() %>%
  dplyr::filter(
    plot_status == "Ranked"
  ) %>%
  dplyr::arrange(
    mean_cpi,
    unit_code
  ) %>%
  dplyr::mutate(
    quintile_num = dplyr::ntile(
      mean_cpi,
      5
    ),
    quintile = paste0(
      "Q",
      quintile_num
    )
  ) %>%
  dplyr::select(
    unit_code,
    mean_cpi,
    quintile_num,
    quintile
  )

if (nrow(rank_df) < 5) {
  stop("有效研究单元不足5个。")
}

if (anyDuplicated(rank_df$unit_code)) {
  stop("五分位结果存在重复研究单元。")
}

plot_sf <- plot_sf %>%
  dplyr::left_join(
    rank_df %>%
      dplyr::select(
        unit_code,
        quintile_num,
        quintile
      ),
    by = "unit_code"
  )

plot_sf$quintile <- factor(
  plot_sf$quintile,
  levels = paste0("Q", 1:5)
)

quintile_summary <- rank_df %>%
  dplyr::group_by(
    quintile
  ) %>%
  dplyr::summarise(
    n_units = dplyr::n(),
    min_cpi = min(mean_cpi),
    median_cpi = stats::median(mean_cpi),
    max_cpi = max(mean_cpi),
    .groups = "drop"
  )

cat("\n五分位统计：\n")
print(quintile_summary)


# ================================================================
# 17. 核对高低颜色
#
# 防止地图与图例再次颠倒
# ================================================================

stopifnot(
  CPI_COLORS[["Q5"]] == "#E02586",
  CPI_COLORS[["Q1"]] == "#6CC165",
  NO_DATA_COLOR == "#D3D0D3"
)

if (
  mean(rank_df$mean_cpi[
    rank_df$quintile == "Q5"
  ]) <
  mean(rank_df$mean_cpi[
    rank_df$quintile == "Q1"
  ])
) {
  stop("Q5 CPI 均值低于 Q1，排序出现错误。")
}

cat("\n颜色与五分位方向 QC 通过。\n")


# ================================================================
# 18. 最终 QC
# ================================================================

cat("\n========== 最终 QC ==========\n")

tie_qc <- rank_df %>%
  dplyr::group_by(
    mean_cpi
  ) %>%
  dplyr::summarise(
    n_units = dplyr::n(),
    n_quintiles = dplyr::n_distinct(
      quintile
    ),
    unit_codes = paste(
      unit_code,
      collapse = ";"
    ),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    n_units > 1,
    n_quintiles > 1
  )

no_cpi_qc <- plot_sf %>%
  sf::st_drop_geometry() %>%
  dplyr::filter(
    has_replant %in% TRUE,
    is.na(mean_cpi)
  ) %>%
  dplyr::transmute(
    unit_code,
    issue = "Replanting exists but CPI is NA"
  )

missing_stats_qc <- plot_sf %>%
  sf::st_drop_geometry() %>%
  dplyr::filter(
    is.na(has_replant)
  ) %>%
  dplyr::transmute(
    unit_code,
    issue = "No SDPT statistical record"
  )

missing_boundary_qc <- match_qc %>%
  dplyr::filter(
    !boundary_found
  ) %>%
  dplyr::transmute(
    unit_code = analysis_code,
    issue = "Boundary not found"
  )

qc_all <- dplyr::bind_rows(
  no_cpi_qc,
  missing_stats_qc,
  missing_boundary_qc
)

save_csv(
  qc_all,
  "全球冲突地图质量检查",
  "检查结果"
)

save_csv(
  tie_qc,
  "全球冲突五分位并列值",
  "检查结果"
)

if (nrow(no_cpi_qc) > 0) {
  print(no_cpi_qc)
  stop("存在有复植却没有有效 CPI 的研究单元。")
}

if (
  sum(plot_sf$plot_status == "Ranked") !=
  nrow(rank_df)
) {
  stop("五分位统计数量不一致。")
}

if (nrow(tie_qc) > 0) {
  warning(
    "部分相同 CPI 值跨越五分位边界。",
    "结果已保留，请核查并列值统计。"
  )
}


# ================================================================
# 19. 保存最终统计 CSV
# ================================================================

save_csv(
  sf::st_drop_geometry(plot_sf),
  "全球国家平均CPI"
)

save_csv(
  quintile_summary,
  "全球冲突五分位分组"
)


# ================================================================
# 20. 转换到 Plate Carrée / EPSG:4326
#
# 仅制图投影转换
# CPI 统计不变
# ================================================================

cat("\n========== 转换绘图投影 ==========\n")

plot_sf_geo <- sf::st_transform(
  plot_sf,
  crs = 4326
)

world_borders_geo <- sf::st_transform(
  world_borders,
  crs = 4326
)

plot_sf_geo <- sf::st_wrap_dateline(
  plot_sf_geo,
  options = c(
    "WRAPDATELINE=YES",
    "DATELINEOFFSET=10"
  ),
  quiet = TRUE
)

world_borders_geo <- sf::st_wrap_dateline(
  world_borders_geo,
  options = c(
    "WRAPDATELINE=YES",
    "DATELINEOFFSET=10"
  ),
  quiet = TRUE
)


# ================================================================
# 21. 绘制全球五分位地图
#
# Q5 粉色：最高20%
# Q1 绿色：最低20%
# 无复植/无数据：#D3D0D3
# ================================================================

make_map <- function() {
  
  map_data <- plot_sf_geo
  
  map_data$fill_group <- as.character(
    map_data$quintile
  )
  
  map_data$fill_group[
    map_data$plot_status != "Ranked"
  ] <- "No data"
  
  map_data$fill_group <- factor(
    map_data$fill_group,
    levels = c(
      paste0("Q", 1:5),
      "No data"
    )
  )
  
  ggplot2::ggplot() +
    
    # 填色地图
    ggplot2::geom_sf(
      data = map_data,
      ggplot2::aes(
        fill = fill_group
      ),
      color = NA
    ) +
    
    # 国家细边界
    ggplot2::geom_sf(
      data = world_borders_geo,
      fill = NA,
      color = BORDER_COLOR,
      linewidth = BORDER_WIDTH
    ) +
    
    ggplot2::scale_fill_manual(
      values = FILL_COLORS,
      guide = "none",
      drop = FALSE,
      na.value = NO_DATA_COLOR
    ) +
    
    ggplot2::coord_sf(
      crs = sf::st_crs(4326),
      default_crs = sf::st_crs(4326),
      xlim = c(LON_MIN, LON_MAX),
      ylim = c(LAT_MIN, LAT_MAX),
      expand = FALSE,
      datum = NA
    ) +
    
    ggplot2::theme_void(
      base_family = FONT_FAMILY
    ) +
    
    ggplot2::theme(
      panel.background = ggplot2::element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.background = ggplot2::element_rect(
        fill = "white",
        color = NA
      ),
      
      panel.border = ggplot2::element_blank(),
      
      legend.position = "none",
      
      plot.margin = ggplot2::margin(
        3, 3, 3, 3,
        unit = "mm"
      )
    )
}


# ================================================================
# 22. 独立图例
#
# 左边色块
# 右边两行文字
# 百分位第一行
# 等级第二行
#
# 左对齐
# 最高 CPI 排最上面
# ================================================================

make_legend <- function() {
  
  legend_df <- data.frame(
    
    Category = factor(
      c(
        "Q5",
        "Q4",
        "Q3",
        "Q2",
        "Q1",
        "No data"
      ),
      levels = c(
        "Q5",
        "Q4",
        "Q3",
        "Q2",
        "Q1",
        "No data"
      )
    ),
    
    line1 = c(
      ">80%",
      "60 to 80%",
      "40 to 60%",
      "20 to 40%",
      "<20%",
      "No data"
    ),
    
    line2 = c(
      "(Very high)",
      "(High)",
      "(Moderate)",
      "(Low)",
      "(Very low)",
      ""
    ),
    
    x_fill = 1.00,
    x_text = 1.28,
    
    y1 = c(
      12, 10, 8, 6, 4, 2
    ),
    
    y2 = c(
      11.35,
      9.35,
      7.35,
      5.35,
      3.35,
      1.35
    )
  )
  
  legend_colors <- c(
    Q5 = CPI_COLORS[["Q5"]],
    Q4 = CPI_COLORS[["Q4"]],
    Q3 = CPI_COLORS[["Q3"]],
    Q2 = CPI_COLORS[["Q2"]],
    Q1 = CPI_COLORS[["Q1"]],
    "No data" = NO_DATA_COLOR
  )
  
  ggplot2::ggplot() +
    
    # 颜色矩形
    ggplot2::geom_tile(
      data = legend_df,
      ggplot2::aes(
        x = x_fill,
        y = y1 - 0.32,
        fill = Category
      ),
      width = 0.24,
      height = 0.62,
      color = NA
    ) +
    
    # 第一行：百分位范围
    ggplot2::geom_text(
      data = legend_df,
      ggplot2::aes(
        x = x_text,
        y = y1,
        label = line1
      ),
      hjust = 0,
      vjust = 0.5,
      family = FONT_FAMILY,
      size = 4.0,
      color = "#222222"
    ) +
    
    # 第二行：等级名称
    ggplot2::geom_text(
      data = legend_df[
        legend_df$line2 != "",
        ,
        drop = FALSE
      ],
      ggplot2::aes(
        x = x_text,
        y = y2,
        label = line2
      ),
      hjust = 0,
      vjust = 0.5,
      family = FONT_FAMILY,
      size = 3.6,
      color = "#555555"
    ) +
    
    ggplot2::scale_fill_manual(
      values = legend_colors,
      guide = "none"
    ) +
    
    ggplot2::coord_cartesian(
      xlim = c(0.78, 3.05),
      ylim = c(1.0, 12.6),
      expand = FALSE,
      clip = "off"
    ) +
    
    ggplot2::theme_void(
      base_family = FONT_FAMILY
    ) +
    
    ggplot2::theme(
      legend.position = "none",
      
      panel.background = ggplot2::element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.background = ggplot2::element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin = ggplot2::margin(
        4, 4, 4, 4,
        unit = "mm"
      )
    )
}


# ================================================================
# 23. 生成两张独立图
# ================================================================

cat("\n========== 开始绘图 ==========\n")

p_map <- make_map()

p_legend <- make_legend()

print(p_map)
print(p_legend)


# ================================================================
# 24. 输出新版本地图
# ================================================================

map_pdf <- save_png_pdf(
  plot = p_map,
  description = "全球冲突五分位地图",
  width = MAP_WIDTH,
  height = MAP_HEIGHT
)


# ================================================================
# 25. 输出新版本图例
# ================================================================

legend_pdf <- save_png_pdf(
  plot = p_legend,
  description = "全球冲突五分位完整图例",
  width = LEGEND_WIDTH,
  height = LEGEND_HEIGHT
)


# ================================================================
# 26. 运行结果
# ================================================================

cat("\n")
cat("====================================================\n")
cat("全球 CPI 五分位地图及图例完成\n")
cat("====================================================\n")

cat("\n版本号：", VERSION, "\n")

cat("\n正确颜色关系：\n")
cat("Q5 最高20%：", CPI_COLORS[["Q5"]], "\n")
cat("Q4：", CPI_COLORS[["Q4"]], "\n")
cat("Q3：", CPI_COLORS[["Q3"]], "\n")
cat("Q2：", CPI_COLORS[["Q2"]], "\n")
cat("Q1 最低20%：", CPI_COLORS[["Q1"]], "\n")
cat("No data：", NO_DATA_COLOR, "\n")

cat("\n参与五分位排名：", nrow(rank_df), "\n")

cat(
  "无复植：",
  sum(plot_sf$plot_status == "No planting"),
  "\n"
)

cat(
  "缺少数据：",
  sum(plot_sf$plot_status == "No data"),
  "\n"
)

cat("\n五分位统计：\n")
print(quintile_summary)

cat("\n输出文件夹：\n")
cat(OUT_DIR, "\n")

cat("\n地图 PDF：\n")
cat(map_pdf, "\n")

cat("\n图例 PDF：\n")
cat(legend_pdf, "\n")


# ================================================================
# 27. 自动打开两份 PDF
# ================================================================

if (.Platform$OS.type == "windows") {
  
  pdf_files <- c(
    map_pdf,
    legend_pdf
  )
  
  for (f in pdf_files) {
    
    if (file.exists(f)) {
      
      shell.exec(
        normalizePath(
          f,
          winslash = "\\",
          mustWork = TRUE
        )
      )
    }
  }
}

cat("\n全部结束。\n")
