if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Co-occurrence of planting trajectories and high-CPI backgrounds inside and outside IPL
# Analysis rules:
# 1. Keep only trajectory types present in the reliable DML results for each country
# 2. IPL status is assigned from the centroid of each 5 km grid cell
# 3. CPI：CPI_total_5km_moll.tif
# 4. High CPI is the 75th percentile of non-zero CPI among included grid cells
# 5. Compare the high-CPI share for the same trajectory inside and outside IPL


# Packages

need_pkgs <- c(
  "sf",
  "terra",
  "dplyr",
  "readr",
  "purrr",
  "tibble",
  "ggplot2",
  "scales"
)

to_install <- need_pkgs[
  !sapply(need_pkgs, requireNamespace, quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
  library(readr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(scales)
})

sf_use_s2(FALSE)


# Paths

# Local paths are defined in config.R
data_dir <- covariate_dir
result_dir <- results_dir

# Output directory for this analysis
out_dir <- file.path(
  result_dir,
  "12_IPL内外轨迹与CPI空间背景"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# Input files

# Reliable DML results
reliable_path <- file.path(
  result_dir,
  "06d_DML可靠结果_剔除数值爆炸.csv"
)

# IPL

# Total CPI raster
cpi_path <- file.path(cpi_dir, "CPI_total_5km_moll.tif")


# Check inputs

if (!file.exists(reliable_path)) {
  stop("找不到可靠DML结果：", reliable_path)
}

if (!file.exists(ipl_path)) {
  stop("找不到IPL文件：", ipl_path)
}

if (!file.exists(cpi_path)) {
  stop("找不到CPI栅格：", cpi_path)
}

if (!dir.exists(traj_shp_dir)) {
  stop("找不到轨迹shp目录：", traj_shp_dir)
}


# Read reliable country-trajectory pairs

reliable_raw <- read_csv(
  reliable_path,
  show_col_types = FALSE
)

required_cols <- c(
  "Country",
  "Trajectory"
)

missing_cols <- setdiff(
  required_cols,
  names(reliable_raw)
)

if (length(missing_cols) > 0) {
  stop(
    "06d可靠结果缺少字段：",
    paste(missing_cols, collapse = ", ")
  )
}


trajectory_order <- c(
  "recurrent_hot",
  "recurrent_cold",
  "longterm_cold",
  "no_clear"
)

trajectory_label <- c(
  "recurrent_hot"  = "Recurrent hot",
  "recurrent_cold" = "Recurrent cold",
  "longterm_cold"  = "Long-term cold",
  "no_clear"       = "No clear pattern"
)

reliable_pairs <- reliable_raw %>%
  filter(
    Trajectory %in% trajectory_order
  ) %>%
  distinct(
    Country,
    Trajectory
  ) %>%
  arrange(
    Country,
    match(Trajectory, trajectory_order)
  )

cat("\n===== 可靠国家—轨迹组合 =====\n")
print(reliable_pairs, n = Inf)

cat(
  "\n可靠国家数量：",
  n_distinct(reliable_pairs$Country),
  "\n"
)

cat(
  "可靠国家—轨迹组合数：",
  nrow(reliable_pairs),
  "\n"
)


# Read CPI and IPL

r_cpi <- rast(cpi_path)

ipl <- st_read(
  ipl_path,
  quiet = TRUE
) %>%
  st_make_valid() %>%
  st_transform(crs(r_cpi))

cat("\n===== CPI信息 =====\n")
print(r_cpi)

cat("\n===== IPL信息 =====\n")
cat("多边形数量：", nrow(ipl), "\n")


# Create trajectory types from CATEGORY

category_to_trajectory <- function(category) {

  case_when(
    category %in% c(6, 7)       ~ "recurrent_hot",
    category %in% c(-6, -7)     ~ "recurrent_cold",
    category %in% c(-3, -4, -5) ~ "longterm_cold",
    category == 0               ~ "no_clear",
    TRUE                        ~ NA_character_
  )
}


# Process one country

process_one_country <- function(iso3) {

  message("\n正在处理国家：", iso3)

  shp_path <- file.path(
    traj_shp_dir,
    paste0(iso3, ".shp")
  )

  if (!file.exists(shp_path)) {
    warning("找不到国家shp，跳过：", shp_path)
    return(NULL)
  }

  # Reliable trajectory types retained for this country
  reliable_traj_iso <- reliable_pairs %>%
    filter(Country == iso3) %>%
    pull(Trajectory) %>%
    unique()

  if (length(reliable_traj_iso) == 0) {
    return(NULL)
  }

  grid_sf <- st_read(
    shp_path,
    quiet = TRUE
  ) %>%
    st_make_valid()

  if (!"CATEGORY" %in% names(grid_sf)) {
    warning(iso3, " 缺少CATEGORY字段，跳过。")
    return(NULL)
  }

  # Transform to the CPI CRS
  grid_sf <- st_transform(
    grid_sf,
    crs(r_cpi)
  )

  # Create trajectory labels and keep only reliable DML trajectories
  grid_sf <- grid_sf %>%
    mutate(
      grid_id = row_number(),
      Trajectory = category_to_trajectory(CATEGORY)
    ) %>%
    filter(
      !is.na(Trajectory),
      Trajectory %in% reliable_traj_iso
    )

  if (nrow(grid_sf) == 0) {
    warning(iso3, " 没有符合可靠轨迹组合的格网。")
    return(NULL)
  }

  # IPL assignment by grid centroid

  ipl_iso <- tryCatch(
    {
      suppressWarnings(
        st_crop(
          ipl,
          st_bbox(grid_sf)
        )
      )
    },
    error = function(e) {
      ipl[0, ]
    }
  )

  grid_pts <- suppressWarnings(
    st_centroid(grid_sf)
  )

  if (nrow(ipl_iso) == 0) {

    ipl_bin <- rep(
      0L,
      nrow(grid_sf)
    )

  } else {

    ipl_bin <- as.integer(
      lengths(
        st_intersects(
          grid_pts,
          ipl_iso
        )
      ) > 0
    )
  }

  # Extract CPI at grid centroids

  cpi_vals <- terra::extract(
    r_cpi,
    vect(grid_pts)
  )

  # The CPI value is normally the second extracted column
  cpi_col <- setdiff(
    names(cpi_vals),
    "ID"
  )[1]

  result <- grid_sf %>%
    st_drop_geometry() %>%
    transmute(
      Country = iso3,
      grid_id = grid_id,
      CATEGORY = CATEGORY,
      Trajectory = Trajectory,
      IPL_bin = ipl_bin,
      CPI = as.numeric(
        cpi_vals[[cpi_col]]
      )
    ) %>%
    filter(
      !is.na(CPI)
    )

  message(
    iso3,
    "：保留格网 ",
    nrow(result),
    " 个；IPL格网 ",
    sum(result$IPL_bin == 1),
    " 个；non-IPL格网 ",
    sum(result$IPL_bin == 0),
    " 个。"
  )

  result
}


# 7. Process all countries in the reliable result set

country_list <- reliable_pairs %>%
  distinct(Country) %>%
  pull(Country)

grid_cpi_all <- map_dfr(
  country_list,
  process_one_country
)

if (nrow(grid_cpi_all) == 0) {
  stop("没有生成任何格网结果，请检查输入文件和国家名称。")
}

cat("\n===== 格网级结果概览 =====\n")
print(
  grid_cpi_all %>%
    count(
      Country,
      Trajectory,
      IPL_bin
    ),
)


# Define the high-CPI threshold
# Across all grid cells included in this analysis:
# use CPI > 0 only;
# values at or above the 75th percentile are High CPI.

nonzero_cpi <- grid_cpi_all$CPI[
  is.finite(grid_cpi_all$CPI) &
    grid_cpi_all$CPI > 0
]

if (length(nonzero_cpi) == 0) {
  stop("纳入分析的格网中没有非零CPI值。")
}

high_cpi_threshold <- as.numeric(
  quantile(
    nonzero_cpi,
    probs = 0.75,
    na.rm = TRUE,
    names = FALSE,
    type = 7
  )
)

cat("\n========================================\n")
cat("非零CPI第75百分位阈值：", high_cpi_threshold, "\n")
cat("CPI >= 该阈值定义为High CPI。\n")
cat("========================================\n")


grid_cpi_all <- grid_cpi_all %>%
  mutate(
    CPI_nonzero = CPI > 0,

    High_CPI = if_else(
      CPI >= high_cpi_threshold,
      1L,
      0L
    ),

    IPL_status = factor(
      if_else(
        IPL_bin == 1,
        "IPL",
        "Non-IPL"
      ),
      levels = c(
        "Non-IPL",
        "IPL"
      )
    ),

    Trajectory_label = recode(
      Trajectory,
      !!!trajectory_label
    ),

    Trajectory_label = factor(
      Trajectory_label,
      levels = unname(
        trajectory_label[trajectory_order]
      )
    )
  )


# Export grid-level data

out_grid <- file.path(
  out_dir,
  "01_可靠国家轨迹_IPL状态_CPI格网级数据.csv"
)

write_excel_csv(
  grid_cpi_all,
  out_grid
)


threshold_table <- tibble(
  threshold_definition =
    "75th percentile of non-zero CPI among all included grids",
  high_cpi_threshold = high_cpi_threshold,
  n_included_grids = nrow(grid_cpi_all),
  n_nonzero_cpi_grids = sum(grid_cpi_all$CPI > 0),
  n_high_cpi_grids = sum(grid_cpi_all$High_CPI == 1)
)

write_excel_csv(
  threshold_table,
  file.path(
    out_dir,
    "02_高CPI阈值信息.csv"
  )
)


# Direct grid-level summary
# Note: this summary is affected by country area and grid-cell counts,
# so it is reported mainly as a description of the full grid distribution.

pooled_summary <- grid_cpi_all %>%
  group_by(
    Trajectory,
    Trajectory_label,
    IPL_status
  ) %>%
  summarise(
    n_grid = n(),

    n_country = n_distinct(Country),

    n_nonzero_cpi = sum(
      CPI > 0,
      na.rm = TRUE
    ),

    share_nonzero_cpi = mean(
      CPI > 0,
      na.rm = TRUE
    ),

    n_high_cpi = sum(
      High_CPI == 1,
      na.rm = TRUE
    ),

    high_cpi_share = mean(
      High_CPI == 1,
      na.rm = TRUE
    ),

    mean_CPI = mean(
      CPI,
      na.rm = TRUE
    ),

    median_CPI = median(
      CPI,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

write_excel_csv(
  pooled_summary,
  file.path(
    out_dir,
    "03_格网汇总_各轨迹_IPL内外高CPI比例.csv"
  )
)


# Country-level summary
# First calculate within each country:
# the high-CPI share for each trajectory × IPL-status group.
# Countries receive equal weights in cross-country summaries,
# preventing large countries with many grid cells from dominating.

country_summary <- grid_cpi_all %>%
  group_by(
    Country,
    Trajectory,
    Trajectory_label,
    IPL_status
  ) %>%
  summarise(
    n_grid = n(),

    n_nonzero_cpi = sum(
      CPI > 0,
      na.rm = TRUE
    ),

    share_nonzero_cpi = mean(
      CPI > 0,
      na.rm = TRUE
    ),

    n_high_cpi = sum(
      High_CPI == 1,
      na.rm = TRUE
    ),

    high_cpi_share = mean(
      High_CPI == 1,
      na.rm = TRUE
    ),

    mean_CPI = mean(
      CPI,
      na.rm = TRUE
    ),

    median_CPI = median(
      CPI,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

write_excel_csv(
  country_summary,
  file.path(
    out_dir,
    "04_国家级_各轨迹_IPL内外高CPI比例.csv"
  )
)


# Equal-country-weight cross-country summary

country_equal_summary <- country_summary %>%
  group_by(
    Trajectory,
    Trajectory_label,
    IPL_status
  ) %>%
  summarise(
    n_country = n_distinct(Country),

    mean_high_cpi_share = mean(
      high_cpi_share,
      na.rm = TRUE
    ),

    median_high_cpi_share = median(
      high_cpi_share,
      na.rm = TRUE
    ),

    sd_high_cpi_share = sd(
      high_cpi_share,
      na.rm = TRUE
    ),

    se_high_cpi_share =
      sd_high_cpi_share / sqrt(n_country),

    ci_low = pmax(
      0,
      mean_high_cpi_share -
        1.96 * se_high_cpi_share
    ),

    ci_high = pmin(
      1,
      mean_high_cpi_share +
        1.96 * se_high_cpi_share
    ),

    .groups = "drop"
  )

write_excel_csv(
  country_equal_summary,
  file.path(
    out_dir,
    "05_国家等权汇总_各轨迹_IPL内外高CPI比例.csv"
  )
)


# 13. IPL - non-IPL difference within the same country and trajectory
# Positive value:
# the trajectory has a higher high-CPI share inside IPL.
# Negative value:
# the trajectory has a higher high-CPI share outside IPL.

country_difference <- country_summary %>%
  select(
    Country,
    Trajectory,
    Trajectory_label,
    IPL_status,
    high_cpi_share,
    n_grid
  ) %>%
  tidyr::pivot_wider(
    names_from = IPL_status,
    values_from = c(
      high_cpi_share,
      n_grid
    )
  ) %>%
  filter(
    !is.na(high_cpi_share_IPL),
    !is.na(`high_cpi_share_Non-IPL`)
  ) %>%
  mutate(
    difference_IPL_minus_nonIPL =
      high_cpi_share_IPL -
      `high_cpi_share_Non-IPL`
  )

write_excel_csv(
  country_difference,
  file.path(
    out_dir,
    "06_国家级_IPL减nonIPL高CPI比例差值.csv"
  )
)


difference_summary <- country_difference %>%
  group_by(
    Trajectory,
    Trajectory_label
  ) %>%
  summarise(
    n_country = n(),

    mean_difference =
      mean(
        difference_IPL_minus_nonIPL,
        na.rm = TRUE
      ),

    median_difference =
      median(
        difference_IPL_minus_nonIPL,
        na.rm = TRUE
      ),

    n_IPL_higher = sum(
      difference_IPL_minus_nonIPL > 0,
      na.rm = TRUE
    ),

    n_nonIPL_higher = sum(
      difference_IPL_minus_nonIPL < 0,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

write_excel_csv(
  difference_summary,
  file.path(
    out_dir,
    "07_轨迹级_IPL与nonIPL高CPI比例差异汇总.csv"
  )
)


# Plot
# Small points: country-level high-CPI shares
# Large points: equal-country-weight mean
# Error bars: 95% CI of the country-level mean

if (.Platform$OS.type == "windows") {
  windowsFonts(
    Arial = windowsFont("Arial")
  )
}

base_family <- "Arial"
base_size <- 7.5

plot_cols <- c(
  "Non-IPL" = "#B8C2CC",
  "IPL" = "#355C7D"
)

p_cpi_share <- ggplot() +

  # Country-level proportions
  geom_point(
    data = country_summary,
    aes(
      x = Trajectory_label,
      y = high_cpi_share,
      color = IPL_status,
      group = interaction(
        Country,
        IPL_status
      )
    ),
    position = position_jitterdodge(
      jitter.width = 0.12,
      dodge.width = 0.50
    ),
    size = 1.25,
    alpha = 0.35
  ) +

  # 95% confidence interval
  geom_errorbar(
    data = country_equal_summary,
    aes(
      x = Trajectory_label,
      ymin = ci_low,
      ymax = ci_high,
      color = IPL_status,
      group = IPL_status
    ),
    position = position_dodge(
      width = 0.50
    ),
    width = 0.10,
    linewidth = 0.45
  ) +

  # Equal-country-weight mean
  geom_point(
    data = country_equal_summary,
    aes(
      x = Trajectory_label,
      y = mean_high_cpi_share,
      fill = IPL_status,
      group = IPL_status
    ),
    position = position_dodge(
      width = 0.50
    ),
    shape = 21,
    size = 3.0,
    stroke = 0.50,
    color = "white"
  ) +

  scale_color_manual(
    values = plot_cols,
    name = NULL
  ) +

  scale_fill_manual(
    values = plot_cols,
    name = NULL
  ) +

  scale_y_continuous(
    labels = percent_format(
      accuracy = 1
    ),
    limits = c(0, NA),
    expand = expansion(
      mult = c(0, 0.08)
    )
  ) +

  labs(
    x = NULL,
    y = "Grids in high-CPI areas"
  ) +

  theme_minimal(
    base_family = base_family,
    base_size = base_size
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
      color = "black",
      size = base_size * 0.90,
      angle = 20,
      hjust = 1
    ),

    axis.text.y = element_text(
      color = "black",
      size = base_size * 0.90
    ),

    axis.title.y = element_text(
      color = "black",
      size = base_size
    ),

    legend.position = "top",

    legend.text = element_text(
      color = "black",
      size = base_size * 0.92
    ),

    legend.key = element_blank(),

    panel.background = element_rect(
      fill = "white",
      color = NA
    ),

    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  ) +

  guides(
    color = guide_legend(
      override.aes = list(
        alpha = 1,
        size = 2.5
      )
    ),

    fill = "none"
  )


print(p_cpi_share)


# Save figure

out_pdf <- file.path(
  out_dir,
  "08_各轨迹_IPL内外高CPI空间背景比例.pdf"
)

out_png <- file.path(
  out_dir,
  "08_各轨迹_IPL内外高CPI空间背景比例.png"
)

ggsave(
  filename = out_pdf,
  plot = p_cpi_share,
  device = cairo_pdf,
  width = 6.8,
  height = 4.2,
  units = "in",
  bg = "white"
)

ggsave(
  filename = out_png,
  plot = p_cpi_share,
  width = 6.8,
  height = 4.2,
  units = "in",
  dpi = 600,
  bg = "white"
)


# Console output

cat("\n============================================================\n")
cat("高CPI阈值\n")
cat("============================================================\n")
print(threshold_table)

cat("\n============================================================\n")
cat("国家等权汇总：各轨迹IPL内外高CPI比例\n")
cat("============================================================\n")
print(country_equal_summary, n = Inf)

cat("\n============================================================\n")
cat("IPL与non-IPL差值汇总\n")
cat("============================================================\n")
print(difference_summary, n = Inf)

cat("\n============================================================\n")
cat("分析完成，结果输出至：\n")
cat(out_dir, "\n")
cat("图对象：p_cpi_share\n")
cat("============================================================\n")
