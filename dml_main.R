if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# DML for IPL effects on planting trajectories
# This script estimates whether IPL status changes the
# probability of each planting trajectory type under comparable
# environmental, human-pressure and accessibility conditions.
# Outcome:
#   y_k = 1 if grid cell belongs to trajectory type k, otherwise 0
# Treatment:
#   d = IPL_bin
# Controls:
#   X = night, temp, precip, travel, elev, slope
# Trajectory groups:
#   Recurrent hot      : CATEGORY %in% c(6, 7)
#   Recurrent cold     : CATEGORY %in% c(-6, -7)
#   Long-term cold     : CATEGORY %in% c(-3, -4, -5)
#   No clear pattern   : CATEGORY == 0
# Interpretation:
#   Positive ATE: IPL increases the probability of this trajectory type.
#   Negative ATE: IPL decreases the probability of this trajectory type.
library(sf)
library(dplyr)
library(purrr)
library(readr)


# paths

# 5 km trajectory shapefile directory

# Output directory
output_dir <- results_dir

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


# list country shapefiles

shp_files <- list.files(
  traj_shp_dir,
  pattern = "\\.shp$",
  full.names = TRUE
)

cat("发现 shp 文件数量：", length(shp_files), "\n")


# function: scan one country

scan_one_country <- function(f) {

  iso3 <- tools::file_path_sans_ext(basename(f))

  x <- st_read(f, quiet = TRUE) %>%
    st_drop_geometry()

  if (!"CATEGORY" %in% names(x)) {
    return(tibble(
      iso3 = iso3,
      N = nrow(x),
      has_CATEGORY = FALSE,
      n_no_clear = NA_integer_,
      n_recurrent_hot = NA_integer_,
      n_recurrent_cold = NA_integer_,
      n_longterm_cold = NA_integer_,
      n_other = NA_integer_
    ))
  }

  tibble(
    iso3 = iso3,
    N = nrow(x),
    has_CATEGORY = TRUE,

    # No clear pattern
    n_no_clear = sum(x$CATEGORY == 0, na.rm = TRUE),

    # Recurrent hot: 6, 7
    n_recurrent_hot = sum(x$CATEGORY %in% c(6, 7), na.rm = TRUE),

    # Recurrent cold: -6, -7
    n_recurrent_cold = sum(x$CATEGORY %in% c(-6, -7), na.rm = TRUE),

    # Long-term cold: -3, -4, -5
    n_longterm_cold = sum(x$CATEGORY %in% c(-3, -4, -5), na.rm = TRUE),

    # EHSA types outside the four DML outcomes
    n_other = sum(
      !x$CATEGORY %in% c(0, 6, 7, -6, -7, -3, -4, -5),
      na.rm = TRUE
    )
  )
}


# scan all countries

country_scan <- map_dfr(shp_files, scan_one_country)

cat("\n===== 原始各国轨迹样本分布 =====\n")
print(country_scan, n = Inf)


# DML eligibility by trajectory
# Initial trajectory screening: sample count > 50

min_y <- 50

country_scan_flag <- country_scan %>%
  mutate(
    # y = 0 count: grid cells not in this trajectory
    y0_recurrent_hot  = N - n_recurrent_hot,
    y0_recurrent_cold = N - n_recurrent_cold,
    y0_longterm_cold  = N - n_longterm_cold,
    y0_no_clear       = N - n_no_clear,

    # Whether this trajectory meets the initial DML candidate rule
    usable_recurrent_hot =
      has_CATEGORY == TRUE &
      n_recurrent_hot > min_y &
      y0_recurrent_hot > min_y,

    usable_recurrent_cold =
      has_CATEGORY == TRUE &
      n_recurrent_cold > min_y &
      y0_recurrent_cold > min_y,

    usable_longterm_cold =
      has_CATEGORY == TRUE &
      n_longterm_cold > min_y &
      y0_longterm_cold > min_y,

    usable_no_clear =
      has_CATEGORY == TRUE &
      n_no_clear > min_y &
      y0_no_clear > min_y
  )

cat("\n===== 加入大于50筛选后的各国轨迹样本分布 =====\n")
print(country_scan_flag, n = Inf)


# save full sample distribution table

out_sample_flag <- file.path(
  output_dir,
  "01_各国轨迹样本分布_大于50筛选.csv"
)

write_excel_csv(
  country_scan_flag,
  out_sample_flag
)

cat("\n已保存：各国轨迹样本分布表\n", out_sample_flag, "\n")


# create usable country-trajectory pair table

usable_country_traj <- bind_rows(

  country_scan_flag %>%
    filter(usable_recurrent_hot) %>%
    transmute(
      iso3,
      trajectory = "recurrent_hot",
      trajectory_cn = "反复热热点",
      N,
      y1 = n_recurrent_hot,
      y0 = y0_recurrent_hot
    ),

  country_scan_flag %>%
    filter(usable_recurrent_cold) %>%
    transmute(
      iso3,
      trajectory = "recurrent_cold",
      trajectory_cn = "反复冷热点",
      N,
      y1 = n_recurrent_cold,
      y0 = y0_recurrent_cold
    ),

  country_scan_flag %>%
    filter(usable_longterm_cold) %>%
    transmute(
      iso3,
      trajectory = "longterm_cold",
      trajectory_cn = "长期冷热点",
      N,
      y1 = n_longterm_cold,
      y0 = y0_longterm_cold
    ),

  country_scan_flag %>%
    filter(usable_no_clear) %>%
    transmute(
      iso3,
      trajectory = "no_clear",
      trajectory_cn = "无明显模式",
      N,
      y1 = n_no_clear,
      y0 = y0_no_clear
    )
) %>%
  arrange(trajectory, iso3)

cat("\n===== 可进入 DML 的国家-轨迹组合 =====\n")
print(usable_country_traj, n = Inf)


# save usable country-trajectory pair table

out_usable_pairs <- file.path(
  output_dir,
  "02_可进入DML的国家轨迹组合_大于50.csv"
)

write_excel_csv(
  usable_country_traj,
  out_usable_pairs
)

cat("\n已保存：可进入DML的国家轨迹组合表\n", out_usable_pairs, "\n")


# quick summary

summary_over50 <- country_scan_flag %>%
  summarise(
    n_country_total = n(),
    n_country_recurrent_hot  = sum(usable_recurrent_hot, na.rm = TRUE),
    n_country_recurrent_cold = sum(usable_recurrent_cold, na.rm = TRUE),
    n_country_longterm_cold  = sum(usable_longterm_cold, na.rm = TRUE),
    n_country_no_clear       = sum(usable_no_clear, na.rm = TRUE)
  )

cat("\n===== 各轨迹可用国家数量汇总 =====\n")
print(summary_over50)


# save summary

out_summary <- file.path(
  output_dir,
  "03_各轨迹可用国家数量汇总_大于50.csv"
)

write_excel_csv(
  summary_over50,
  out_summary
)

cat("\n已保存：各轨迹可用国家数量汇总表\n", out_summary, "\n")


# optional: check other CATEGORY codes
# Check CATEGORY codes outside the four DML outcomes

other_countries <- country_scan %>%
  filter(!is.na(n_other), n_other > 0) %>%
  pull(iso3)

check_category_codes <- function(iso3) {

  f <- file.path(traj_shp_dir, paste0(iso3, ".shp"))

  st_read(f, quiet = TRUE) %>%
    st_drop_geometry() %>%
    count(CATEGORY, PATTERN, sort = TRUE) %>%
    mutate(iso3 = iso3, .before = 1)
}

if (length(other_countries) > 0) {

  other_category_tab <- map_dfr(other_countries, check_category_codes)

  out_other_category <- file.path(
    output_dir,
    "04_其他未归类CATEGORY代码检查.csv"
  )

  write_excel_csv(
    other_category_tab,
    out_other_category
  )

  cat("\n已保存：其他未归类CATEGORY代码检查表\n", out_other_category, "\n")

} else {

  cat("\n没有发现其他未归类 CATEGORY 编码。\n")
}


# done

cat("\n全部完成。输出目录为：\n", output_dir, "\n")


# DML: IPL status and the probability of planting-trajectory types
# Goal:
#   Compare 5 km grid cells under similar environmental, human-pressure, and accessibility conditions,
#   estimating the adjusted association between IPL status and each trajectory outcome.
# CPI is not included in the main DML.
# CPI is analyzed separately as a trajectory × CPI × IPL spatial background.
# y = membership in a given trajectory type
# d = IPL_bin
# X = night, temp, precip, travel, elev, slope
# IPL assignment:
#   based on whether the 5 km grid centroid falls inside IPL.
# Input:
#   02_可进入DML的国家轨迹组合_大于50.csv
# Output:
#   05_DML全部结果_IPL对各轨迹出现概率影响.csv
#   06_DML成功结果_IPL对各轨迹出现概率影响.csv
#   07_DML跳过与失败记录.csv
#   08_DML状态汇总.csv


# packages

library(terra)
library(sf)
library(dplyr)
library(readr)
library(purrr)
library(tibble)
library(data.table)
library(DoubleML)
library(mlr3)
library(mlr3learners)


# paths

# Base data directory: covariates and IPL
data_dir <- covariate_dir

# 5 km planting-trajectory shapefile directory

# Output directory
output_dir <- results_dir

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


# vector paths

# IPL input

# Eligible country-trajectory pairs from the screening step
usable_pair_path <- file.path(
  output_dir,
  "02_可进入DML的国家轨迹组合_大于50.csv"
)


# sample thresholds

# Minimum y = 1 sample count
min_y1 <- 50

# Minimum y = 0 sample count
min_y0 <- 50

# Minimum IPL and non-IPL sample counts
min_d <- 50

# Minimum count in each 2 × 2 cell
# Prevents a trajectory from appearing in only one IPL-status group despite adequate totals
min_cell <- 5


# check input files

if (!file.exists(ipl_path)) {
  stop("找不到IPL：", ipl_path)
}

if (!file.exists(usable_pair_path)) {
  stop("找不到候选国家-轨迹组合表：", usable_pair_path)
}

if (!dir.exists(traj_shp_dir)) {
  stop("找不到 5km 轨迹 shp 文件夹：", traj_shp_dir)
}


# read candidate country-trajectory pairs

usable_pairs <- read_csv(
  usable_pair_path,
  show_col_types = FALSE
)

cat("\n===== 可进入 DML 的国家-轨迹组合 =====\n")
print(usable_pairs, n = Inf)


# load 1km covariate rasters
# Extract mean values to 5 km polygons

night_r <- rast(
  night_path
)

temp_r <- rast(
  temp_path
)

prec_r <- rast(
  precip_path
)

travel_r <- rast(
  travel_path
)

elev_r <- rast(
  elev_path
)

slope_r <- rast(
  slope_path
)

stack_x <- c(
  night_r,
  temp_r,
  prec_r,
  travel_r,
  elev_r,
  slope_r
)

names(stack_x) <- c(
  "night",
  "temp",
  "precip",
  "travel",
  "elev",
  "slope"
)

cat("\n===== DML 协变量栅格 =====\n")
print(stack_x)


# read IPL

ipl <- st_read(ipl_path, quiet = TRUE)

ipl <- st_make_valid(ipl)

# Transform to the covariate raster CRS
ipl <- st_transform(ipl, crs(stack_x))

cat("\n===== IPL loaded =====\n")
cat("IPL polygon number:", nrow(ipl), "\n")


# helper: safe value

safe_val <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  } else {
    return(as.numeric(x))
  }
}


# helper: create y by trajectory

make_y <- function(df, trajectory) {

  if (trajectory == "recurrent_hot") {
    return(ifelse(df$CATEGORY %in% c(6, 7), 1, 0))
  }

  if (trajectory == "recurrent_cold") {
    return(ifelse(df$CATEGORY %in% c(-6, -7), 1, 0))
  }

  if (trajectory == "longterm_cold") {
    return(ifelse(df$CATEGORY %in% c(-3, -4, -5), 1, 0))
  }

  if (trajectory == "no_clear") {
    return(ifelse(df$CATEGORY == 0, 1, 0))
  }

  stop("未知轨迹类型：", trajectory)
}


# helper: trajectory Chinese name

trajectory_to_cn <- function(trajectory) {

  dplyr::case_when(
    trajectory == "recurrent_hot"  ~ "反复热热点",
    trajectory == "recurrent_cold" ~ "反复冷热点",
    trajectory == "longterm_cold"  ~ "长期冷热点",
    trajectory == "no_clear"       ~ "无明显模式",
    TRUE                           ~ trajectory
  )
}


# helper: prepare one country dataframe

prepare_country_df <- function(iso3) {

  shp_path <- file.path(traj_shp_dir, paste0(iso3, ".shp"))

  if (!file.exists(shp_path)) {
    stop("找不到国家 shp 文件：", shp_path)
  }

  message("读取国家 shp：", iso3)

  grid_sf <- st_read(shp_path, quiet = TRUE)
  grid_sf <- st_make_valid(grid_sf)

  if (!"CATEGORY" %in% names(grid_sf)) {
    stop("该国家 shp 缺少 CATEGORY 字段：", iso3)
  }

  # Transform to the covariate CRS
  grid_sf <- st_transform(grid_sf, crs(stack_x))

  # Add grid_id
  grid_sf <- grid_sf %>%
    mutate(grid_id = row_number())

  # IPL assignment by centroid

  # Crop IPL polygons to the country grid bbox before intersection tests
  ipl_iso <- tryCatch({
    suppressWarnings(st_crop(ipl, st_bbox(grid_sf)))
  }, error = function(e) {
    ipl[0, ]
  })

  if (nrow(ipl_iso) == 0) {

    grid_sf <- grid_sf %>%
      mutate(IPL_bin = 0L)

  } else {

    # Assign IPL status from the 5 km grid centroid
    grid_pts <- suppressWarnings(st_centroid(grid_sf))

    hits <- lengths(st_intersects(grid_pts, ipl_iso)) > 0

    grid_sf <- grid_sf %>%
      mutate(
        IPL_bin = ifelse(hits, 1L, 0L)
      )
  }

  # Extract 1km covariates to 5km polygons

  x_vals <- terra::extract(
    stack_x,
    vect(grid_sf),
    fun = mean,
    na.rm = TRUE
  )

  # Join extracted attributes
  df <- grid_sf %>%
    st_drop_geometry() %>%
    bind_cols(
      x_vals %>%
        as_tibble() %>%
        select(-ID)
    )

  return(df)
}


# helper: run one DML

run_one_dml <- function(df_country, iso3, trajectory) {

  trajectory_cn <- trajectory_to_cn(trajectory)

  df <- df_country %>%
    mutate(
      y = make_y(., trajectory),
      d = IPL_bin
    ) %>%
    select(
      y, d,
      night, temp, precip, travel, elev, slope
    ) %>%
    filter(
      complete.cases(.)
    )

  # sample diagnostics

  N <- nrow(df)

  N_y1 <- sum(df$y == 1, na.rm = TRUE)
  N_y0 <- sum(df$y == 0, na.rm = TRUE)

  N_IPL <- sum(df$d == 1, na.rm = TRUE)
  N_nonIPL <- sum(df$d == 0, na.rm = TRUE)

  N_y1_IPL <- sum(df$y == 1 & df$d == 1, na.rm = TRUE)
  N_y1_nonIPL <- sum(df$y == 1 & df$d == 0, na.rm = TRUE)

  N_y0_IPL <- sum(df$y == 0 & df$d == 1, na.rm = TRUE)
  N_y0_nonIPL <- sum(df$y == 0 & df$d == 0, na.rm = TRUE)

  # skip if sample insufficient

  skip_reason <- NA_character_

  if (N_y1 <= min_y1) {
    skip_reason <- "Skip(y1<=50)"
  } else if (N_y0 <= min_y0) {
    skip_reason <- "Skip(y0<=50)"
  } else if (N_IPL <= min_d) {
    skip_reason <- "Skip(IPL<=50)"
  } else if (N_nonIPL <= min_d) {
    skip_reason <- "Skip(nonIPL<=50)"
  } else if (N_y1_IPL < min_cell) {
    skip_reason <- "Skip(y1_IPL<5)"
  } else if (N_y1_nonIPL < min_cell) {
    skip_reason <- "Skip(y1_nonIPL<5)"
  } else if (N_y0_IPL < min_cell) {
    skip_reason <- "Skip(y0_IPL<5)"
  } else if (N_y0_nonIPL < min_cell) {
    skip_reason <- "Skip(y0_nonIPL<5)"
  }

  if (!is.na(skip_reason)) {

    return(tibble(
      Country = iso3,
      Trajectory = trajectory,
      Trajectory_CN = trajectory_cn,
      Method = skip_reason,
      ATE = NA_real_,
      SE = NA_real_,
      P = NA_real_,
      CI_low = NA_real_,
      CI_high = NA_real_,
      N = N,
      N_y1 = N_y1,
      N_y0 = N_y0,
      N_IPL = N_IPL,
      N_nonIPL = N_nonIPL,
      N_y1_IPL = N_y1_IPL,
      N_y1_nonIPL = N_y1_nonIPL,
      N_y0_IPL = N_y0_IPL,
      N_y0_nonIPL = N_y0_nonIPL
    ))
  }

  # DoubleML data

  dml_df <- df %>%
    mutate(
      y = as.numeric(y),
      d = as.numeric(d)
    )

  dml_data <- DoubleMLData$new(
    data = as.data.table(dml_df),
    y_col = "y",
    d_cols = "d",
    x_cols = c(
      "night",
      "temp",
      "precip",
      "travel",
      "elev",
      "slope"
    )
  )

  # learners

  # y is binary, but ml_g in the IRM estimates E[Y|X,D], so a regression learner is used
  ml_g <- lrn(
    "regr.ranger",
    num.trees = 500,
    min.node.size = 5
  )

  # d is binary; a classifier is used for the propensity score
  ml_m <- lrn(
    "classif.ranger",
    predict_type = "prob",
    num.trees = 500,
    min.node.size = 5
  )

  # DoubleML IRM

  set.seed(123)

  result <- tryCatch({

    dml_irm <- DoubleMLIRM$new(
      data = dml_data,
      ml_g = ml_g,
      ml_m = ml_m,
      n_folds = 5,
      score = "ATE"
    )

    dml_irm$fit()

    coef <- safe_val(dml_irm$coef)
    se <- safe_val(dml_irm$se)
    pval <- safe_val(dml_irm$pval)

    tibble(
      Country = iso3,
      Trajectory = trajectory,
      Trajectory_CN = trajectory_cn,
      Method = "DoubleMLIRM_ATE",
      ATE = coef,
      SE = se,
      P = pval,
      CI_low = coef - 1.96 * se,
      CI_high = coef + 1.96 * se,
      N = N,
      N_y1 = N_y1,
      N_y0 = N_y0,
      N_IPL = N_IPL,
      N_nonIPL = N_nonIPL,
      N_y1_IPL = N_y1_IPL,
      N_y1_nonIPL = N_y1_nonIPL,
      N_y0_IPL = N_y0_IPL,
      N_y0_nonIPL = N_y0_nonIPL
    )

  }, error = function(e) {

    tibble(
      Country = iso3,
      Trajectory = trajectory,
      Trajectory_CN = trajectory_cn,
      Method = paste0("Error: ", e$message),
      ATE = NA_real_,
      SE = NA_real_,
      P = NA_real_,
      CI_low = NA_real_,
      CI_high = NA_real_,
      N = N,
      N_y1 = N_y1,
      N_y0 = N_y0,
      N_IPL = N_IPL,
      N_nonIPL = N_nonIPL,
      N_y1_IPL = N_y1_IPL,
      N_y1_nonIPL = N_y1_nonIPL,
      N_y0_IPL = N_y0_IPL,
      N_y0_nonIPL = N_y0_nonIPL
    )
  })

  return(result)
}


# run DML loop

results <- list()

country_list <- unique(usable_pairs$iso3)

cat("\n===== 开始 DML 循环 =====\n")
cat("国家数量：", length(country_list), "\n")

for (iso in country_list) {

  cat("\n----------------------------------------\n")
  cat("Country:", iso, "\n")
  cat("----------------------------------------\n")

  df_country <- tryCatch({

    prepare_country_df(iso)

  }, error = function(e) {

    message("国家数据准备失败：", iso, " | ", e$message)

    failed_pairs <- usable_pairs %>%
      filter(iso3 == iso)

    fail_res <- failed_pairs %>%
      transmute(
        Country = iso3,
        Trajectory = trajectory,
        Trajectory_CN = if ("trajectory_cn" %in% names(.)) trajectory_cn else trajectory_to_cn(trajectory),
        Method = paste0("Country_prepare_error: ", e$message),
        ATE = NA_real_,
        SE = NA_real_,
        P = NA_real_,
        CI_low = NA_real_,
        CI_high = NA_real_,
        N = NA_integer_,
        N_y1 = NA_integer_,
        N_y0 = NA_integer_,
        N_IPL = NA_integer_,
        N_nonIPL = NA_integer_,
        N_y1_IPL = NA_integer_,
        N_y1_nonIPL = NA_integer_,
        N_y0_IPL = NA_integer_,
        N_y0_nonIPL = NA_integer_
      )

    results[[length(results) + 1]] <<- fail_res

    return(NULL)
  })

  if (is.null(df_country)) {
    next
  }

  this_pairs <- usable_pairs %>%
    filter(iso3 == iso)

  for (i in seq_len(nrow(this_pairs))) {

    traj <- this_pairs$trajectory[i]

    cat("运行 DML:", iso, "-", traj, "\n")

    res <- run_one_dml(
      df_country = df_country,
      iso3 = iso,
      trajectory = traj
    )

    print(res)

    results[[length(results) + 1]] <- res
  }

  rm(df_country)
  gc()
}


# bind results

dml_results <- bind_rows(results)

cat("\n===== DML 全部结果 =====\n")
print(dml_results, n = Inf)


# save all results

out_all <- file.path(
  output_dir,
  "05_DML全部结果_IPL对各轨迹出现概率影响.csv"
)

write_excel_csv(
  dml_results,
  out_all
)

cat("\n已保存：DML 全部结果\n", out_all, "\n")


# save successful results only

dml_success <- dml_results %>%
  filter(Method == "DoubleMLIRM_ATE")

out_success <- file.path(
  output_dir,
  "06_DML成功结果_IPL对各轨迹出现概率影响.csv"
)

write_excel_csv(
  dml_success,
  out_success
)

cat("\n已保存：DML 成功结果\n", out_success, "\n")


# save skipped / failed records

dml_skipped <- dml_results %>%
  filter(Method != "DoubleMLIRM_ATE")

out_skipped <- file.path(
  output_dir,
  "07_DML跳过与失败记录.csv"
)

write_excel_csv(
  dml_skipped,
  out_skipped
)

cat("\n已保存：DML 跳过与失败记录\n", out_skipped, "\n")


# save status summary

dml_status_summary <- dml_results %>%
  count(Method, sort = TRUE)

out_status <- file.path(
  output_dir,
  "08_DML状态汇总.csv"
)

write_excel_csv(
  dml_status_summary,
  out_status
)

cat("\n已保存：DML 状态汇总\n", out_status, "\n")


# save trajectory-level summary

dml_trajectory_summary <- dml_results %>%
  group_by(Trajectory, Trajectory_CN, Method) %>%
  summarise(
    n_country_trajectory = n(),
    n_success = sum(Method == "DoubleMLIRM_ATE", na.rm = TRUE),
    .groups = "drop"
  )

out_traj_summary <- file.path(
  output_dir,
  "09_DML各轨迹运行情况汇总.csv"
)

write_excel_csv(
  dml_trajectory_summary,
  out_traj_summary
)

cat("\n已保存：DML 各轨迹运行情况汇总\n", out_traj_summary, "\n")


# done

cat("\n🎉 完成：IPL 对不同造林轨迹出现概率的 DML 估计。\n")
cat("输出目录：\n", output_dir, "\n")
