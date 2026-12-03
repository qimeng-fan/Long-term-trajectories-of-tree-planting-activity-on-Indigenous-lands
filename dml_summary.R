if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Summary of reliable DML results:
# IPL effects on planting trajectory probabilities
# Summary rules:
# Main summary uses 06d_DML可靠结果_剔除数值爆炸.csv
#   2. Track all attempted, successful, excluded, and reliable DML estimates
# "Most often highest" is defined as:
#        among countries with at least two reliable trajectory estimates,
#        the trajectory is the within-country highest-ATE type.
#   4. Keep clear, interpretable summaries rather than additional outlier metrics:
#        - trajectory with the highest overall mean ATE
#        - trajectory most often ranked first in rankable countries
#        - trajectory with the highest IPL effect in each country
#        - countries with a large gap between the first- and second-ranked effects
#        - ranking reversals where the country-level top type differs from the overall top type
# Note:
#   ATE > 0 indicates that, after adjustment,
#   IPL status is associated with a higher probability of the trajectory.
#   ATE < 0 indicates that, after adjustment,
#   IPL status is associated with a lower probability of the trajectory.
#   These are not raw within-IPL proportions.


# packages

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
})


# user settings

# Output directory, shared with the main DML script
output_dir <- results_dir

# Reliable-result file
reliable_file <- "06d_DML可靠结果_剔除数值爆炸.csv"

# All DML attempts
all_dml_file <- "05_DML全部结果_IPL对各轨迹出现概率影响.csv"

# Successful DML estimates
success_dml_file <- "06_DML成功结果_IPL对各轨迹出现概率影响.csv"

# Skipped and failed estimates
skipped_dml_file <- "07_DML跳过与失败记录.csv"

# Minimum number of reliable trajectory types for within-country ranking
min_types_for_country_rank <- 2

# Threshold for a large gap between the first- and second-ranked types
# Unit: percentage points
large_gap_threshold <- 10

# Significance threshold
sig_threshold <- 0.05

# Output folder
summary_out_dir <- file.path(
  output_dir,
  "10_IPL效应模式总结_基于06d可靠结果"
)

dir.create(summary_out_dir, recursive = TRUE, showWarnings = FALSE)


# helper functions

fmt_num <- function(x, digits = 2) {
  ifelse(
    is.na(x),
    "NA",
    formatC(x, format = "f", digits = digits)
  )
}

fmt_pct <- function(x, digits = 1) {
  paste0(fmt_num(100 * x, digits), "%")
}

read_if_exists <- function(path) {
  if (file.exists(path)) {
    read_csv(path, show_col_types = FALSE)
  } else {
    NULL
  }
}

trajectory_label_fun <- function(x) {
  case_when(
    x == "recurrent_hot"  ~ "Recurrent hot",
    x == "recurrent_cold" ~ "Recurrent cold",
    x == "no_clear"       ~ "No clear pattern",
    x == "longterm_cold"  ~ "Long-term cold",
    TRUE ~ x
  )
}

trajectory_cn_fun <- function(x) {
  case_when(
    x == "recurrent_hot"  ~ "反复热热点",
    x == "recurrent_cold" ~ "反复冷热点",
    x == "no_clear"       ~ "无明显模式",
    x == "longterm_cold"  ~ "长期冷热点",
    TRUE ~ x
  )
}


# file paths

reliable_path <- file.path(output_dir, reliable_file)
all_dml_path <- file.path(output_dir, all_dml_file)
success_dml_path <- file.path(output_dir, success_dml_file)
skipped_dml_path <- file.path(output_dir, skipped_dml_file)

if (!file.exists(reliable_path)) {
  stop("找不到可靠 DML 结果文件：", reliable_path)
}

dml_reliable_raw <- read_csv(
  reliable_path,
  show_col_types = FALSE
)

dml_all_raw <- read_if_exists(all_dml_path)
dml_success_raw <- read_if_exists(success_dml_path)
dml_skipped_raw <- read_if_exists(skipped_dml_path)


# required columns check

required_cols <- c(
  "Country",
  "Trajectory",
  "ATE",
  "SE",
  "P",
  "CI_low",
  "CI_high"
)

missing_cols <- setdiff(required_cols, names(dml_reliable_raw))

if (length(missing_cols) > 0) {
  stop(
    "可靠结果文件缺少必要列：",
    paste(missing_cols, collapse = ", ")
  )
}


# 1. Attempted, successful, reliable, and excluded DML estimates

# Reliable-result key
reliable_keys <- dml_reliable_raw %>%
  distinct(Country, Trajectory) %>%
  mutate(is_reliable = TRUE)

# Successful estimates that did not enter the reliable-result set
if (!is.null(dml_success_raw)) {

  success_keys <- dml_success_raw %>%
    distinct(Country, Trajectory) %>%
    left_join(reliable_keys, by = c("Country", "Trajectory")) %>%
    mutate(
      is_reliable = if_else(is.na(is_reliable), FALSE, is_reliable),
      reliability_status = if_else(
        is_reliable,
        "Reliable after explosion filtering",
        "Successful DML but excluded after explosion filtering"
      )
    )

  excluded_success <- success_keys %>%
    filter(!is_reliable)

} else {

  success_keys <- NULL
  excluded_success <- NULL
}

# Status of all original DML attempts
if (!is.null(dml_all_raw)) {

  dml_attempt_status <- dml_all_raw %>%
    mutate(
      trajectory_label = trajectory_label_fun(Trajectory),
      trajectory_cn_label = trajectory_cn_fun(Trajectory),
      original_status = case_when(
        Method == "DoubleMLIRM_ATE" ~ "DML success before reliability filtering",
        TRUE ~ Method
      )
    ) %>%
    left_join(reliable_keys, by = c("Country", "Trajectory")) %>%
    mutate(
      is_reliable = if_else(is.na(is_reliable), FALSE, is_reliable),
      final_status = case_when(
        Method != "DoubleMLIRM_ATE" ~ "Skipped or failed in original DML",
        Method == "DoubleMLIRM_ATE" & is_reliable ~ "Reliable result used in final summary",
        Method == "DoubleMLIRM_ATE" & !is_reliable ~ "Successful but excluded after explosion filtering",
        TRUE ~ "Other"
      )
    )

  dml_attempt_summary <- dml_attempt_status %>%
    count(final_status, name = "n_country_trajectory") %>%
    arrange(desc(n_country_trajectory))

  dml_attempt_by_trajectory <- dml_attempt_status %>%
    count(
      Trajectory,
      trajectory_label,
      trajectory_cn_label,
      final_status,
      name = "n_country_trajectory"
    ) %>%
    arrange(Trajectory, final_status)

  write_excel_csv(
    dml_attempt_status,
    file.path(summary_out_dir, "00_DML全部尝试_可靠与剔除状态明细.csv")
  )

  write_excel_csv(
    dml_attempt_summary,
    file.path(summary_out_dir, "00a_DML全部尝试_状态汇总.csv")
  )

  write_excel_csv(
    dml_attempt_by_trajectory,
    file.path(summary_out_dir, "00b_DML全部尝试_分轨迹状态汇总.csv")
  )

} else {

  dml_attempt_status <- NULL

  dml_attempt_summary <- tibble(
    final_status = "Original DML all-result file not found",
    n_country_trajectory = NA_integer_
  )

  dml_attempt_by_trajectory <- tibble()
}


# Clean reliable results

summary_df <- dml_reliable_raw %>%
  mutate(
    trajectory_label = trajectory_label_fun(Trajectory),
    trajectory_cn_label = trajectory_cn_fun(Trajectory),

    ATE_pp = ATE * 100,
    SE_pp = SE * 100,
    CI_low_pp = CI_low * 100,
    CI_high_pp = CI_high * 100,

    sig_label = case_when(
      P < 0.001 ~ "***",
      P < 0.01  ~ "**",
      P < 0.05  ~ "*",
      TRUE ~ ""
    ),

    is_positive = ATE_pp > 0,
    is_sig_positive = ATE_pp > 0 & P < sig_threshold,
    is_negative = ATE_pp < 0,
    is_sig_negative = ATE_pp < 0 & P < sig_threshold
  ) %>%
  filter(!is.na(ATE_pp))

n_reliable_pair <- nrow(summary_df)
n_reliable_country <- n_distinct(summary_df$Country)
n_reliable_trajectory <- n_distinct(summary_df$Trajectory)


# Country plot order
#    Same ordering rule as the figure:
#    use Recurrent hot ATE where available, otherwise mean ATE

country_rank_for_plot <- summary_df %>%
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
  arrange(desc(rank_score)) %>%
  mutate(country_plot_order = row_number())

summary_df <- summary_df %>%
  left_join(
    country_rank_for_plot %>% select(Country, country_plot_order),
    by = "Country"
  )


# 4. Trajectory with the highest overall mean IPL ATE

overall_type_summary <- summary_df %>%
  group_by(Trajectory, trajectory_label, trajectory_cn_label) %>%
  summarise(
    n_reliable_countries = n_distinct(Country),
    mean_ATE_pp = mean(ATE_pp, na.rm = TRUE),
    median_ATE_pp = median(ATE_pp, na.rm = TRUE),
    min_ATE_pp = min(ATE_pp, na.rm = TRUE),
    max_ATE_pp = max(ATE_pp, na.rm = TRUE),

    n_positive = sum(is_positive, na.rm = TRUE),
    share_positive = n_positive / n_reliable_countries,

    n_sig_positive = sum(is_sig_positive, na.rm = TRUE),
    share_sig_positive = n_sig_positive / n_reliable_countries,

    n_negative = sum(is_negative, na.rm = TRUE),
    share_negative = n_negative / n_reliable_countries,

    n_sig_negative = sum(is_sig_negative, na.rm = TRUE),
    share_sig_negative = n_sig_negative / n_reliable_countries,

    .groups = "drop"
  ) %>%
  arrange(desc(mean_ATE_pp)) %>%
  mutate(overall_rank = row_number())

write_excel_csv(
  overall_type_summary,
  file.path(summary_out_dir, "01_总体平均ATE最高的轨迹类型.csv")
)


# Within-country ranking:
#    keep countries with at least min_types_for_country_rank reliable trajectory estimates

country_type_count <- summary_df %>%
  count(Country, name = "n_reliable_types_in_country")

rankable_countries <- country_type_count %>%
  filter(n_reliable_types_in_country >= min_types_for_country_rank)

non_rankable_countries <- country_type_count %>%
  filter(n_reliable_types_in_country < min_types_for_country_rank)

country_rank_table <- summary_df %>%
  inner_join(rankable_countries, by = "Country") %>%
  group_by(Country) %>%
  arrange(desc(ATE_pp), .by_group = TRUE) %>%
  mutate(
    country_rank = row_number()
  ) %>%
  ungroup()

write_excel_csv(
  country_rank_table,
  file.path(summary_out_dir, "02_国家内轨迹ATE排序_至少两个可靠轨迹.csv")
)

write_excel_csv(
  non_rankable_countries,
  file.path(summary_out_dir, "02a_无法国家内排序_可靠轨迹少于两个的国家.csv")
)


# Highest IPL ATE within each rankable country

country_top_type <- country_rank_table %>%
  filter(country_rank == 1) %>%
  select(
    Country,
    country_plot_order,
    n_reliable_types_in_country,
    top_Trajectory = Trajectory,
    top_trajectory_label = trajectory_label,
    top_trajectory_cn_label = trajectory_cn_label,
    top_ATE_pp = ATE_pp,
    top_CI_low_pp = CI_low_pp,
    top_CI_high_pp = CI_high_pp,
    top_P = P,
    top_sig_label = sig_label
  ) %>%
  arrange(country_plot_order)

write_excel_csv(
  country_top_type,
  file.path(summary_out_dir, "03_各国可靠轨迹中ATE最高的类型.csv")
)


# 7. Trajectory most often ranked highest
#    Option B:
#    share of rankable countries where a trajectory ranks first

n_rankable_country <- n_distinct(country_rank_table$Country)

type_top1_across_countries <- country_rank_table %>%
  mutate(
    is_country_top1 = country_rank == 1
  ) %>%
  group_by(Trajectory, trajectory_label, trajectory_cn_label) %>%
  summarise(
    n_rankable_countries_with_type = n_distinct(Country),
    n_country_top1 = sum(is_country_top1, na.rm = TRUE),
    share_top1_among_rankable_countries = n_country_top1 / n_rankable_country,
    share_top1_among_countries_with_type = n_country_top1 / n_rankable_countries_with_type,
    mean_ATE_pp_in_rankable_countries = mean(ATE_pp, na.rm = TRUE),
    median_ATE_pp_in_rankable_countries = median(ATE_pp, na.rm = TRUE),
    n_sig_positive = sum(is_sig_positive, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    is_top_in_most_rankable_countries =
      share_top1_among_rankable_countries > 0.5
  ) %>%
  arrange(
    desc(n_country_top1),
    desc(share_top1_among_rankable_countries),
    desc(mean_ATE_pp_in_rankable_countries)
  )

write_excel_csv(
  type_top1_across_countries,
  file.path(summary_out_dir, "04_多数国家中排名第一的轨迹类型_方案B.csv")
)


# 8. Gap between the first- and second-ranked trajectories

country_top_gap <- country_rank_table %>%
  group_by(Country) %>%
  arrange(country_rank, .by_group = TRUE) %>%
  summarise(
    country_plot_order = first(country_plot_order),
    n_reliable_types_in_country = first(n_reliable_types_in_country),

    top_Trajectory = Trajectory[country_rank == 1][1],
    top_trajectory_label = trajectory_label[country_rank == 1][1],
    top_trajectory_cn_label = trajectory_cn_label[country_rank == 1][1],
    top_ATE_pp = ATE_pp[country_rank == 1][1],
    top_P = P[country_rank == 1][1],

    second_Trajectory = Trajectory[country_rank == 2][1],
    second_trajectory_label = trajectory_label[country_rank == 2][1],
    second_trajectory_cn_label = trajectory_cn_label[country_rank == 2][1],
    second_ATE_pp = ATE_pp[country_rank == 2][1],

    gap_top_second_pp = top_ATE_pp - second_ATE_pp,
    .groups = "drop"
  ) %>%
  mutate(
    is_large_gap = gap_top_second_pp >= large_gap_threshold
  ) %>%
  arrange(desc(gap_top_second_pp))

large_gap_countries <- country_top_gap %>%
  filter(is_large_gap)

write_excel_csv(
  country_top_gap,
  file.path(summary_out_dir, "05_各国最高与第二高ATE差距.csv")
)

write_excel_csv(
  large_gap_countries,
  file.path(summary_out_dir, "05a_最高与第二高ATE差距较大的国家.csv")
)


# Ranking reversals:
#    country-level top type != overall highest-mean-ATE type

global_top <- overall_type_summary %>%
  slice(1)

global_top_Trajectory <- global_top$Trajectory[1]
global_top_label <- global_top$trajectory_label[1]
global_top_cn_label <- global_top$trajectory_cn_label[1]

ranking_reversal_countries <- country_top_type %>%
  mutate(
    global_top_Trajectory = global_top_Trajectory,
    global_top_label = global_top_label,
    global_top_cn_label = global_top_cn_label,
    has_top1_reversal = top_Trajectory != global_top_Trajectory
  ) %>%
  filter(has_top1_reversal) %>%
  arrange(country_plot_order)

write_excel_csv(
  ranking_reversal_countries,
  file.path(summary_out_dir, "06_国家最高类型与总体最高类型不同_排序反转.csv")
)


# Short summary of negative effects:
#     retained to avoid reporting only positive effects

negative_effect_summary <- summary_df %>%
  group_by(Trajectory, trajectory_label, trajectory_cn_label) %>%
  summarise(
    n_reliable_countries = n_distinct(Country),
    n_negative = sum(is_negative, na.rm = TRUE),
    share_negative = n_negative / n_reliable_countries,
    n_sig_negative = sum(is_sig_negative, na.rm = TRUE),
    share_sig_negative = n_sig_negative / n_reliable_countries,
    mean_ATE_pp = mean(ATE_pp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(n_sig_negative), desc(share_negative))

write_excel_csv(
  negative_effect_summary,
  file.path(summary_out_dir, "07_负向ATE简要汇总.csv")
)


# Generate Chinese result text

n_all_attempt <- if (!is.null(dml_all_raw)) nrow(dml_all_raw) else NA_integer_
n_success_before_filter <- if (!is.null(dml_success_raw)) nrow(dml_success_raw) else NA_integer_
n_excluded_success <- if (!is.null(excluded_success)) nrow(excluded_success) else NA_integer_
n_skipped_failed <- if (!is.null(dml_all_raw)) {
  sum(dml_all_raw$Method != "DoubleMLIRM_ATE", na.rm = TRUE)
} else {
  NA_integer_
}

top_overall <- overall_type_summary %>% slice(1)

top1_leader <- type_top1_across_countries %>% slice(1)

n_large_gap <- nrow(large_gap_countries)
n_reversal <- nrow(ranking_reversal_countries)
n_non_rankable <- nrow(non_rankable_countries)

large_gap_text_cn <- if (n_large_gap > 0) {
  large_gap_countries %>%
    mutate(
      item = paste0(
        Country, " 中 ",
        top_trajectory_cn_label,
        " 为最高 IPL 效应类型，且比第二高类型 ",
        second_trajectory_cn_label,
        " 高 ",
        fmt_num(gap_top_second_pp),
        " 个百分点"
      )
    ) %>%
    pull(item) %>%
    paste(collapse = "；")
} else {
  paste0(
    "没有国家的最高类型与第二高类型差距达到 ",
    large_gap_threshold,
    " 个百分点"
  )
}

reversal_text_cn <- if (n_reversal > 0) {
  ranking_reversal_countries %>%
    mutate(
      item = paste0(
        Country, " 的最高 IPL 效应类型为 ",
        top_trajectory_cn_label,
        "，不同于总体平均 ATE 最高的 ",
        global_top_cn_label
      )
    ) %>%
    pull(item) %>%
    paste(collapse = "；")
} else {
  "没有发现国家内最高类型与总体平均 ATE 最高类型不同的排序反转"
}

negative_top <- negative_effect_summary %>%
  arrange(desc(n_sig_negative), desc(share_negative)) %>%
  slice(1)

negative_text_cn <- if (!is.na(negative_top$n_sig_negative) &&
                        negative_top$n_sig_negative > 0) {
  paste0(
    "此外，负向效应结果显示，",
    negative_top$trajectory_cn_label,
    " 在 ",
    negative_top$n_sig_negative,
    " 个可靠国家结果中表现为显著负效应，提示 IPL 对部分轨迹类型也可能存在降低其出现概率的作用。"
  )
} else {
  "此外，可靠结果中没有某一轨迹类型表现出大量显著负向 IPL 效应。"
}

cn_results_text <- paste0(
  "### 基于可靠 DML 结果的 IPL 效应模式总结\n\n",

  "本部分基于剔除数值爆炸值后的可靠 DML 结果文件 `",
  reliable_file,
  "`，总结 IPL（IPL）对不同造林轨迹出现概率的影响模式。需要强调的是，这里的指标不是 IPL 内部各轨迹类型的原始占比，而是在控制夜间灯光、温度、降水、到城市旅行时间、海拔和坡度等协变量后，IPL 状态对某一轨迹类型出现概率的平均处理效应（ATE）。因此，正的 ATE 表示 IPL 相对于非 IPL 提高该轨迹类型出现的概率，负的 ATE 则表示 IPL 降低该轨迹类型出现的概率。\n\n",

  "在原始 DML 尝试层面，共有 ",
  ifelse(is.na(n_all_attempt), "NA", n_all_attempt),
  " 个国家—轨迹组合记录。其中，成功完成 DML 估计的组合数为 ",
  ifelse(is.na(n_success_before_filter), "NA", n_success_before_filter),
  "，跳过或失败的组合数为 ",
  ifelse(is.na(n_skipped_failed), "NA", n_skipped_failed),
  "。在成功估计的结果中，有 ",
  ifelse(is.na(n_excluded_success), "NA", n_excluded_success),
  " 个组合未进入最终可靠结果，主要对应后续数值爆炸值或不可靠结果剔除。最终用于本部分结果总结的可靠国家—轨迹组合数为 ",
  n_reliable_pair,
  "，涉及 ",
  n_reliable_country,
  " 个国家和 ",
  n_reliable_trajectory,
  " 类轨迹。\n\n",

  "总体平均效应显示，IPL 对 ",
  top_overall$trajectory_cn_label,
  " 的正向影响最强。该类型在可靠结果中的平均 ATE 为 ",
  fmt_num(top_overall$mean_ATE_pp),
  " 个百分点，中位数 ATE 为 ",
  fmt_num(top_overall$median_ATE_pp),
  " 个百分点；在 ",
  top_overall$n_positive,
  " 个可靠国家结果中表现为正效应，占该类型可靠结果的 ",
  fmt_pct(top_overall$share_positive),
  "，其中 ",
  top_overall$n_sig_positive,
  " 个为 0.05 水平下的显著正效应。\n\n",

  "进一步从国家内排序看，本研究只对至少具有 ",
  min_types_for_country_rank,
  " 个可靠轨迹结果的国家进行比较，以避免只有一个轨迹结果时被动排名第一的问题。共有 ",
  n_rankable_country,
  " 个国家满足国家内排序条件，另有 ",
  n_non_rankable,
  " 个国家因可靠轨迹类型少于 ",
  min_types_for_country_rank,
  " 个而不参与国家内排序。在这些可排序国家中，",
  top1_leader$trajectory_cn_label,
  " 成为国家内 IPL 效应最高类型的次数最多，共在 ",
  top1_leader$n_country_top1,
  " 个国家中排名第一，占所有可排序国家的 ",
  fmt_pct(top1_leader$share_top1_among_rankable_countries),
  "。这说明，在国家内相对比较的意义上，该类型是最经常表现为最高 IPL 效应的轨迹类型。\n\n",

  "国家内部差距结果显示，共有 ",
  n_large_gap,
  " 个国家的最高 IPL 效应类型与第二高类型之间的差距达到或超过 ",
  large_gap_threshold,
  " 个百分点。具体包括：",
  large_gap_text_cn,
  "。这些国家说明 IPL 的影响并非均匀分布在所有可靠轨迹类型上，而是更集中地体现在某一主导轨迹类型上。\n\n",

  "排序反转结果显示，共有 ",
  n_reversal,
  " 个国家的国家内最高 IPL 效应类型不同于总体平均 ATE 最高的类型。具体包括：",
  reversal_text_cn,
  "。这说明，虽然总体平均上某一轨迹类型的 IPL 效应最高，但在部分国家中，IPL 影响最强的轨迹类型会发生变化，反映出明显的国家背景依赖性。\n\n",

  negative_text_cn,
  "\n\n",

  "综上，可靠 DML 结果表明，IPL 对造林轨迹出现概率的影响具有明显的类型差异和国家差异。解释时应区分三个层次：第一，总体平均 ATE 最高的轨迹类型；第二，在多数可排序国家中经常排名第一的轨迹类型；第三，在特定国家中表现出明显主导效应或排序反转的轨迹类型。所有这些结论均应理解为基于可靠 DML 估计的 ATE 模式，而不是 IPL 内部原始轨迹比例的比较。\n"
)

writeLines(
  cn_results_text,
  con = file.path(summary_out_dir, "08_IPL效应模式_中文结果文字.txt"),
  useBytes = TRUE
)


# Generate English result text

large_gap_text_en <- if (n_large_gap > 0) {
  large_gap_countries %>%
    mutate(
      item = paste0(
        Country, " was dominated by ",
        top_trajectory_label,
        ", whose IPL effect exceeded the second-highest type, ",
        second_trajectory_label,
        ", by ",
        fmt_num(gap_top_second_pp),
        " percentage points"
      )
    ) %>%
    pull(item) %>%
    paste(collapse = "; ")
} else {
  paste0(
    "no country showed a gap of at least ",
    large_gap_threshold,
    " percentage points between the highest and second-highest IPL effects"
  )
}

reversal_text_en <- if (n_reversal > 0) {
  ranking_reversal_countries %>%
    mutate(
      item = paste0(
        Country, " had ",
        top_trajectory_label,
        " as the highest-effect type, rather than the overall highest-ATE type, ",
        global_top_label
      )
    ) %>%
    pull(item) %>%
    paste(collapse = "; ")
} else {
  "no country showed a reversal between the country-level top type and the overall highest-ATE type"
}

negative_text_en <- if (!is.na(negative_top$n_sig_negative) &&
                        negative_top$n_sig_negative > 0) {
  paste0(
    "In addition, the negative-effect summary shows that ",
    negative_top$trajectory_label,
    " had significant negative IPL effects in ",
    negative_top$n_sig_negative,
    " reliable country-level estimates, suggesting that IPL status may also reduce the probability of some trajectory types."
  )
} else {
  "In addition, no trajectory type showed a large number of significant negative IPL effects in the reliable results."
}

en_results_text <- paste0(
  "### Patterns of IPL effects based on reliable DML estimates\n\n",

  "This section summarizes the effects of IPL on the probability of different planting trajectory types using the reliable DML results after excluding numerically explosive estimates, based on the file `",
  reliable_file,
  "`. The quantity summarized here is not the raw proportion of trajectory types within IPL. Instead, it is the average treatment effect (ATE) of IPL status on the probability of each trajectory type, after controlling for night-time lights, temperature, precipitation, travel time to cities, elevation, and slope. A positive ATE indicates that IPL status increases the probability of a given trajectory type relative to non-IPL areas, whereas a negative ATE indicates a decrease in that probability.\n\n",

  "At the level of original DML attempts, there were ",
  ifelse(is.na(n_all_attempt), "NA", n_all_attempt),
  " country–trajectory records. Among them, ",
  ifelse(is.na(n_success_before_filter), "NA", n_success_before_filter),
  " were successfully estimated by DML, while ",
  ifelse(is.na(n_skipped_failed), "NA", n_skipped_failed),
  " were skipped or failed. Among the successful estimates, ",
  ifelse(is.na(n_excluded_success), "NA", n_excluded_success),
  " did not enter the final reliable-result set, corresponding to estimates excluded during the subsequent numerical-explosion or reliability filtering step. The final summary is based on ",
  n_reliable_pair,
  " reliable country–trajectory estimates, covering ",
  n_reliable_country,
  " countries and ",
  n_reliable_trajectory,
  " trajectory types.\n\n",

  "The overall average effects show that IPL had the strongest positive effect on ",
  top_overall$trajectory_label,
  ". For this type, the mean ATE was ",
  fmt_num(top_overall$mean_ATE_pp),
  " percentage points, and the median ATE was ",
  fmt_num(top_overall$median_ATE_pp),
  " percentage points. It showed positive effects in ",
  top_overall$n_positive,
  " reliable country-level estimates, accounting for ",
  fmt_pct(top_overall$share_positive),
  " of the reliable estimates for this type, with ",
  top_overall$n_sig_positive,
  " significant positive effects at the 0.05 level.\n\n",

  "For within-country ranking, we only compared countries with at least ",
  min_types_for_country_rank,
  " reliable trajectory estimates. This avoids treating a country with only one reliable trajectory estimate as having a meaningful top-ranked type. In total, ",
  n_rankable_country,
  " countries met this requirement, while ",
  n_non_rankable,
  " countries were excluded from within-country ranking because they had fewer than ",
  min_types_for_country_rank,
  " reliable trajectory types. Among these rankable countries, ",
  top1_leader$trajectory_label,
  " most frequently ranked first, being the highest IPL-effect type in ",
  top1_leader$n_country_top1,
  " countries, or ",
  fmt_pct(top1_leader$share_top1_among_rankable_countries),
  " of all rankable countries. This indicates that, in relative within-country terms, this type most often showed the strongest IPL effect.\n\n",

  "The within-country gap analysis identified ",
  n_large_gap,
  " countries where the highest IPL-effect type exceeded the second-highest type by at least ",
  large_gap_threshold,
  " percentage points. These cases were: ",
  large_gap_text_en,
  ". These countries suggest that IPL effects are not evenly distributed across reliable trajectory types, but are concentrated in a dominant trajectory type.\n\n",

  "The ranking-reversal analysis identified ",
  n_reversal,
  " countries where the country-level highest-effect type differed from the overall highest-ATE type. These cases were: ",
  reversal_text_en,
  ". This indicates that although one trajectory type may dominate the overall average pattern, the trajectory type most strongly affected by IPL status can differ across countries, suggesting substantial country-level heterogeneity.\n\n",

  negative_text_en,
  "\n\n",

  "Overall, the reliable DML results show that the effects of IPL status on planting trajectory probabilities vary across both trajectory types and countries. The interpretation should distinguish three levels: first, the trajectory type with the highest overall average ATE; second, the type that most frequently ranks first within rankable countries; and third, the country-specific dominant effects and ranking reversals. All conclusions should be interpreted as patterns in reliable DML-based ATEs, not as comparisons of raw trajectory proportions within IPL.\n"
)

writeLines(
  en_results_text,
  con = file.path(summary_out_dir, "09_IPL_effect_pattern_English_results.txt"),
  useBytes = TRUE
)


# Markdown combined output

md_text <- paste0(
  "# IPL effect pattern summary based on reliable DML estimates\n\n",
  "## 中文结果\n\n",
  cn_results_text,
  "\n\n---\n\n",
  "## English results\n\n",
  en_results_text
)

writeLines(
  md_text,
  con = file.path(summary_out_dir, "10_IPL效应模式_summary_CN_EN.md"),
  useBytes = TRUE
)


# Print outputs

cat("\n============================================================\n")
cat("DML 尝试状态汇总\n")
cat("============================================================\n")
print(dml_attempt_summary, n = Inf)

cat("\n============================================================\n")
cat("总体平均 ATE 最高的轨迹类型\n")
cat("============================================================\n")
print(overall_type_summary, n = Inf)

cat("\n============================================================\n")
cat("方案 B：在可排序国家中排名第一最多的轨迹类型\n")
cat("============================================================\n")
print(type_top1_across_countries, n = Inf)

cat("\n============================================================\n")
cat("各国可靠轨迹中 ATE 最高的类型\n")
cat("============================================================\n")
print(country_top_type, n = Inf)

cat("\n============================================================\n")
cat("最高与第二高 ATE 差距较大的国家\n")
cat("============================================================\n")
print(large_gap_countries, n = Inf)

cat("\n============================================================\n")
cat("排序反转国家\n")
cat("============================================================\n")
print(ranking_reversal_countries, n = Inf)

cat("\n============================================================\n")
cat("中文结果文字\n")
cat("============================================================\n")
cat(cn_results_text)

cat("\n============================================================\n")
cat("English results text\n")
cat("============================================================\n")
cat(en_results_text)

cat("\n\n全部结果已保存至：\n")
cat(summary_out_dir, "\n")
