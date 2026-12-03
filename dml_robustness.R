if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# DML robustness checks + plots in one script
# Run the robustness checks first, then build the plot objects
# Figures are not saved in this script

# Packages

library(terra)
library(sf)
library(dplyr)
library(readr)
library(purrr)
library(tibble)
library(tidyr)
library(data.table)
library(DoubleML)
library(mlr3)
library(mlr3learners)
library(ggplot2)
library(forcats)
library(stringr)
library(scales)

need_pkgs <- c("ranger", "glmnet")
to_install <- need_pkgs[!sapply(need_pkgs, requireNamespace, quietly = TRUE)]
if (length(to_install) > 0) install.packages(to_install)

if (.Platform$OS.type == "windows") {
  windowsFonts(Arial = windowsFont("Arial"))
}

base_family <- "Arial"
base_size_pt <- 7.5


# Paths

data_dir <- covariate_dir


output_dir <- results_dir
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


usable_pair_path <- file.path(
  output_dir,
  "02_可进入DML的国家轨迹组合_大于50.csv"
)


# Thresholds

min_y1 <- 50
min_y0 <- 50
min_d <- 50
min_cell <- 5


# Check inputs

if (!file.exists(ipl_path)) {
  stop("找不到IPL：", ipl_path)
}

if (!file.exists(usable_pair_path)) {
  stop("找不到候选国家-轨迹组合表：", usable_pair_path)
}

if (!dir.exists(traj_shp_dir)) {
  stop("找不到 5km 轨迹 shp 文件夹：", traj_shp_dir)
}


# Read usable pairs

usable_pairs <- read_csv(
  usable_pair_path,
  show_col_types = FALSE
)

cat("\n===== 可进入稳健性检验的国家-轨迹组合 =====\n")
print(usable_pairs, n = Inf)


# Load covariate rasters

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

cat("\n===== 协变量栅格 =====\n")
print(stack_x)


# Read IPL

ipl <- st_read(ipl_path, quiet = TRUE)
ipl <- st_make_valid(ipl)
ipl <- st_transform(ipl, crs(stack_x))

cat("\n===== IPL loaded =====\n")
cat("IPL polygon number:", nrow(ipl), "\n")


# Helper functions

safe_val <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  } else {
    return(as.numeric(x))
  }
}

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

trajectory_to_cn <- function(trajectory) {

  dplyr::case_when(
    trajectory == "recurrent_hot"  ~ "反复热热点",
    trajectory == "recurrent_cold" ~ "反复冷热点",
    trajectory == "longterm_cold"  ~ "长期冷热点",
    trajectory == "no_clear"       ~ "无明显模式",
    TRUE                           ~ trajectory
  )
}


# Prepare one country dataframe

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

  grid_sf <- st_transform(grid_sf, crs(stack_x))

  grid_sf <- grid_sf %>%
    mutate(grid_id = row_number())

  # IPL assignment by centroid

  ipl_iso <- tryCatch({
    suppressWarnings(st_crop(ipl, st_bbox(grid_sf)))
  }, error = function(e) {
    ipl[0, ]
  })

  if (nrow(ipl_iso) == 0) {

    grid_sf <- grid_sf %>%
      mutate(IPL_bin = 0L)

  } else {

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

  df <- grid_sf %>%
    st_drop_geometry() %>%
    bind_cols(
      x_vals %>%
        as_tibble() %>%
        select(-ID)
    )

  return(df)
}


# Robustness design

control_sets <- list(

  full_controls = c(
    "night",
    "temp",
    "precip",
    "travel",
    "elev",
    "slope"
  ),

  no_night = c(
    "temp",
    "precip",
    "travel",
    "elev",
    "slope"
  ),

  no_climate = c(
    "night",
    "travel",
    "elev",
    "slope"
  )
)

make_learners <- function(learner_name) {

  if (learner_name == "random_forest") {

    ml_g <- lrn(
      "regr.ranger",
      num.trees = 500,
      min.node.size = 5
    )

    ml_m <- lrn(
      "classif.ranger",
      predict_type = "prob",
      num.trees = 500,
      min.node.size = 5
    )

    return(list(
      ml_g = ml_g,
      ml_m = ml_m
    ))
  }

  if (learner_name == "lasso") {

    ml_g <- lrn(
      "regr.cv_glmnet",
      alpha = 1
    )

    ml_m <- lrn(
      "classif.cv_glmnet",
      alpha = 1,
      predict_type = "prob"
    )

    return(list(
      ml_g = ml_g,
      ml_m = ml_m
    ))
  }

  if (learner_name == "linear") {

    ml_g <- lrn(
      "regr.lm"
    )

    ml_m <- lrn(
      "classif.log_reg",
      predict_type = "prob"
    )

    return(list(
      ml_g = ml_g,
      ml_m = ml_m
    ))
  }

  stop("未知 learner_name：", learner_name)
}

robust_config <- tidyr::crossing(
  learner_name = c("random_forest", "lasso", "linear"),
  control_set = names(control_sets)
) %>%
  mutate(
    config_id = paste(learner_name, control_set, sep = "__")
  )

cat("\n===== 稳健性检验配置 =====\n")
print(robust_config, n = Inf)


# Run one robustness DML

run_one_dml_robust <- function(
    df_country,
    iso3,
    trajectory,
    learner_name,
    control_set_name,
    x_cols
) {

  trajectory_cn <- trajectory_to_cn(trajectory)

  df <- df_country %>%
    mutate(
      y = make_y(., trajectory),
      d = IPL_bin
    ) %>%
    select(
      y,
      d,
      all_of(x_cols)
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
      Learner = learner_name,
      Control_Set = control_set_name,
      X_cols = paste(x_cols, collapse = ", "),
      Config = paste(learner_name, control_set_name, sep = "__"),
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
    x_cols = x_cols
  )

  learners <- make_learners(learner_name)

  ml_g <- learners$ml_g
  ml_m <- learners$ml_m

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
      Learner = learner_name,
      Control_Set = control_set_name,
      X_cols = paste(x_cols, collapse = ", "),
      Config = paste(learner_name, control_set_name, sep = "__"),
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
      Learner = learner_name,
      Control_Set = control_set_name,
      X_cols = paste(x_cols, collapse = ", "),
      Config = paste(learner_name, control_set_name, sep = "__"),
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


# Run robustness loop

robust_results <- list()

country_list <- unique(usable_pairs$iso3)

cat("\n===== 开始 DML 稳健性检验循环 =====\n")
cat("国家数量：", length(country_list), "\n")
cat("每个国家-轨迹组合配置数量：", nrow(robust_config), "\n")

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

    fail_res <- tidyr::crossing(
      failed_pairs,
      robust_config
    ) %>%
      transmute(
        Country = iso3,
        Trajectory = trajectory,
        Trajectory_CN = if ("trajectory_cn" %in% names(.)) trajectory_cn else trajectory_to_cn(trajectory),
        Learner = learner_name,
        Control_Set = control_set,
        X_cols = NA_character_,
        Config = config_id,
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

    robust_results[[length(robust_results) + 1]] <<- fail_res

    return(NULL)
  })

  if (is.null(df_country)) {
    next
  }

  this_pairs <- usable_pairs %>%
    filter(iso3 == iso)

  for (i in seq_len(nrow(this_pairs))) {

    traj <- this_pairs$trajectory[i]

    for (j in seq_len(nrow(robust_config))) {

      learner_name_j <- robust_config$learner_name[j]
      control_set_j <- robust_config$control_set[j]
      x_cols_j <- control_sets[[control_set_j]]

      cat(
        "运行 Robust DML:",
        iso,
        "-",
        traj,
        "-",
        learner_name_j,
        "-",
        control_set_j,
        "\n"
      )

      res <- run_one_dml_robust(
        df_country = df_country,
        iso3 = iso,
        trajectory = traj,
        learner_name = learner_name_j,
        control_set_name = control_set_j,
        x_cols = x_cols_j
      )

      print(res)

      robust_results[[length(robust_results) + 1]] <- res
    }
  }

  rm(df_country)
  gc()
}


# Bind and save CSV outputs

dml_robust_results <- bind_rows(robust_results)

cat("\n===== DML 稳健性检验全部结果 =====\n")
print(dml_robust_results, n = Inf)

out_robust_all <- file.path(
  output_dir,
  "10_DML稳健性检验_全部结果.csv"
)

write_excel_csv(
  dml_robust_results,
  out_robust_all
)

dml_robust_success <- dml_robust_results %>%
  filter(Method == "DoubleMLIRM_ATE")

out_robust_success <- file.path(
  output_dir,
  "11_DML稳健性检验_成功结果.csv"
)

write_excel_csv(
  dml_robust_success,
  out_robust_success
)

dml_robust_skipped <- dml_robust_results %>%
  filter(Method != "DoubleMLIRM_ATE")

out_robust_skipped <- file.path(
  output_dir,
  "12_DML稳健性检验_跳过与失败记录.csv"
)

write_excel_csv(
  dml_robust_skipped,
  out_robust_skipped
)

dml_robust_config_summary <- dml_robust_results %>%
  count(
    Learner,
    Control_Set,
    Method,
    sort = TRUE
  )

out_robust_config_summary <- file.path(
  output_dir,
  "13_DML稳健性检验_配置汇总.csv"
)

write_excel_csv(
  dml_robust_config_summary,
  out_robust_config_summary
)

dml_robust_trajectory_summary <- dml_robust_results %>%
  group_by(
    Trajectory,
    Trajectory_CN,
    Learner,
    Control_Set,
    Method
  ) %>%
  summarise(
    n_country_trajectory = n(),
    n_success = sum(Method == "DoubleMLIRM_ATE", na.rm = TRUE),
    .groups = "drop"
  )

out_robust_traj_summary <- file.path(
  output_dir,
  "14_DML稳健性检验_各轨迹运行情况汇总.csv"
)

write_excel_csv(
  dml_robust_trajectory_summary,
  out_robust_traj_summary
)

# baseline comparison
baseline_like <- dml_robust_success %>%
  filter(
    Learner == "random_forest",
    Control_Set == "full_controls"
  ) %>%
  select(
    Country,
    Trajectory,
    Trajectory_CN,
    Baseline_ATE = ATE,
    Baseline_SE = SE,
    Baseline_P = P
  )

robust_compare <- dml_robust_success %>%
  left_join(
    baseline_like,
    by = c("Country", "Trajectory", "Trajectory_CN")
  ) %>%
  mutate(
    ATE_diff_from_RF_full = ATE - Baseline_ATE,
    same_sign_as_RF_full = case_when(
      is.na(Baseline_ATE) | is.na(ATE) ~ NA,
      Baseline_ATE == 0 | ATE == 0 ~ NA,
      sign(Baseline_ATE) == sign(ATE) ~ TRUE,
      TRUE ~ FALSE
    )
  )

out_robust_compare <- file.path(
  output_dir,
  "15_DML稳健性检验_相对基准模型比较.csv"
)

write_excel_csv(
  robust_compare,
  out_robust_compare
)

cat("\n🎉 完成：DML 稳健性检验，并已生成 CSV 结果。\n")


# Plot preparation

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

learner_label <- c(
  "random_forest" = "RF",
  "lasso"         = "LASSO",
  "linear"        = "Linear"
)

control_label <- c(
  "full_controls" = "Full",
  "no_night"      = "No night",
  "no_climate"    = "No climate"
)

config_order <- c(
  "random_forest__full_controls",
  "random_forest__no_night",
  "random_forest__no_climate",
  "lasso__full_controls",
  "lasso__no_night",
  "lasso__no_climate",
  "linear__full_controls",
  "linear__no_night",
  "linear__no_climate"
)

config_label <- c(
  "random_forest__full_controls" = "RF\nFull",
  "random_forest__no_night"      = "RF\nNo night",
  "random_forest__no_climate"    = "RF\nNo climate",
  "lasso__full_controls"         = "LASSO\nFull",
  "lasso__no_night"              = "LASSO\nNo night",
  "lasso__no_climate"            = "LASSO\nNo climate",
  "linear__full_controls"        = "Linear\nFull",
  "linear__no_night"             = "Linear\nNo night",
  "linear__no_climate"           = "Linear\nNo climate"
)

plot_df <- dml_robust_success %>%
  mutate(
    Trajectory = factor(Trajectory, levels = trajectory_order),
    Trajectory_label = recode(as.character(Trajectory), !!!trajectory_label),
    Config = factor(Config, levels = config_order),
    Config_label = recode(as.character(Config), !!!config_label),
    Country = factor(Country),
    sig = case_when(
      P < 0.001 ~ "***",
      P < 0.01  ~ "**",
      P < 0.05  ~ "*",
      TRUE      ~ ""
    )
  )

ate_lim <- max(abs(plot_df$ATE), na.rm = TRUE)


# Plot 1: ATE heatmap

p_heat <- ggplot(
  plot_df,
  aes(x = Config, y = fct_rev(Country), fill = ATE)
) +
  geom_tile(color = "white", linewidth = 0.35) +
  geom_text(
    aes(label = sig),
    family = base_family,
    size = base_size_pt / .pt * 0.9,
    color = "black"
  ) +
  facet_wrap(
    ~ Trajectory_label,
    ncol = 1,
    scales = "free_y"
  ) +
  scale_x_discrete(
    labels = config_label
  ) +
  scale_fill_gradient2(
    low = "#5086C4",
    mid = "white",
    high = "#B55489",
    midpoint = 0,
    limits = c(-ate_lim, ate_lim),
    name = "ATE"
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_family = base_family, base_size = base_size_pt) +
  theme(
    panel.grid = element_blank(),
    strip.text = element_text(
      family = base_family,
      face = "plain",
      size = base_size_pt,
      color = "black"
    ),
    axis.text.x = element_text(
      family = base_family,
      size = base_size_pt * 0.85,
      color = "black",
      angle = 0,
      hjust = 0.5
    ),
    axis.text.y = element_text(
      family = base_family,
      size = base_size_pt,
      color = "black"
    ),
    legend.position = "right",
    legend.title = element_text(size = base_size_pt),
    legend.text = element_text(size = base_size_pt * 0.9),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )


# Plot 2: ATE forest plot

forest_df <- plot_df %>%
  mutate(
    Config_label = factor(Config_label, levels = config_label[config_order])
  )

p_forest <- ggplot(
  forest_df,
  aes(
    x = ATE,
    y = Config_label,
    color = Learner
  )
) +
  geom_vline(
    xintercept = 0,
    color = "#666666",
    linewidth = 0.35,
    linetype = "dashed"
  ) +
  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.18,
    linewidth = 0.35,
    alpha = 0.85
  ) +
  geom_point(size = 1.5) +
  facet_grid(
    Trajectory_label ~ Country,
    scales = "free_x"
  ) +
  scale_color_manual(
    values = c(
      "random_forest" = "#5086C4",
      "lasso" = "#4C6C43",
      "linear" = "#B55489"
    ),
    labels = learner_label,
    name = NULL
  ) +
  labs(
    x = "ATE",
    y = NULL
  ) +
  theme_minimal(base_family = base_family, base_size = base_size_pt) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    strip.text = element_text(
      family = base_family,
      face = "plain",
      size = base_size_pt,
      color = "black"
    ),
    axis.text.x = element_text(
      family = base_family,
      size = base_size_pt * 0.85,
      color = "black"
    ),
    axis.text.y = element_text(
      family = base_family,
      size = base_size_pt * 0.82,
      color = "black"
    ),
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )


# Plot 3: sign consistency plot

sign_df <- robust_compare %>%
  mutate(
    Trajectory = factor(Trajectory, levels = trajectory_order),
    Trajectory_label = recode(as.character(Trajectory), !!!trajectory_label),
    Config = factor(Config, levels = config_order),
    Config_label = recode(as.character(Config), !!!config_label),
    Country = factor(Country),
    sign_class = case_when(
      Learner == "random_forest" & Control_Set == "full_controls" ~ "Baseline",
      same_sign_as_RF_full == TRUE ~ "Same sign",
      same_sign_as_RF_full == FALSE ~ "Opposite sign",
      TRUE ~ "NA"
    ),
    sign_class = factor(
      sign_class,
      levels = c("Baseline", "Same sign", "Opposite sign", "NA")
    )
  )

p_sign <- ggplot(
  sign_df,
  aes(x = Config, y = fct_rev(Country), fill = sign_class)
) +
  geom_tile(color = "white", linewidth = 0.35) +
  facet_wrap(
    ~ Trajectory_label,
    ncol = 1,
    scales = "free_y"
  ) +
  scale_x_discrete(
    labels = config_label
  ) +
  scale_fill_manual(
    values = c(
      "Baseline" = "#2F384A",
      "Same sign" = "#63BA45",
      "Opposite sign" = "#F0A19A",
      "NA" = "#D5D9E5"
    ),
    name = NULL,
    drop = FALSE
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_family = base_family, base_size = base_size_pt) +
  theme(
    panel.grid = element_blank(),
    strip.text = element_text(
      family = base_family,
      face = "plain",
      size = base_size_pt,
      color = "black"
    ),
    axis.text.x = element_text(
      family = base_family,
      size = base_size_pt * 0.85,
      color = "black",
      angle = 0,
      hjust = 0.5
    ),
    axis.text.y = element_text(
      family = base_family,
      size = base_size_pt,
      color = "black"
    ),
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )


# Show plots

p_heat
p_forest
p_sign

cat("\n完成：稳健性检验已运行，三个图对象已生成：p_heat, p_forest, p_sign。\n")
