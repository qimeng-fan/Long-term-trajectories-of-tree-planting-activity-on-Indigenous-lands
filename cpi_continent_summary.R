if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Continent-level summary of CPI co-occurrence results
# Input:
# 12_IPL内外轨迹与CPI空间背景/diagnostics_四项判断/
# 00_重新计算_国家级_nonzero与highCPI汇总.csv
# Output:
# Continent-level summary table
# 2. Continent-level IPL - non-IPL difference table
# Continent-level point-and-line plot
# Auto-generated Chinese result paragraph


# Packages

need_pkgs <- c(
  "dplyr",
  "readr",
  "tidyr",
  "tibble",
  "ggplot2",
  "scales",
  "stringr"
)

to_install <- need_pkgs[
  !sapply(need_pkgs, requireNamespace, quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(scales)
  library(stringr)
})


# Paths

result_dir <- results_dir

cpi_dir <- file.path(
  result_dir,
  "12_IPL内外轨迹与CPI空间背景"
)

out_dir <- file.path(
  cpi_dir,
  "regional_continent_summary"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


country_summary_path <- file.path(
  cpi_dir,
  "04_国家级_各轨迹_IPL内外高CPI比例.csv"
)

if (!file.exists(country_summary_path)) {
  stop("找不到国家级CPI汇总表：", country_summary_path)
}


# Read country-level results

country_summary <- read_csv(
  country_summary_path,
  show_col_types = FALSE
)

cat("\n===== 国家级结果字段 =====\n")
print(names(country_summary))

required_cols <- c(
  "Country",
  "Trajectory",
  "Trajectory_label",
  "IPL_status",
  "n_grid",
  "share_nonzero_cpi",
  "high_cpi_share"
)

missing_cols <- setdiff(
  required_cols,
  names(country_summary)
)

if (length(missing_cols) > 0) {
  stop(
    "国家级汇总表缺少字段：",
    paste(missing_cols, collapse = ", ")
  )
}


# Country-to-region mapping
# Mapping for the 20 countries in the reliable DML result set.
# Add countries here if the reliable-result set changes.

country_region <- tibble::tribble(
  ~Country, ~Region,

  # Latin America
  "PAN", "Latin America",
  "ARG", "Latin America",
  "VEN", "Latin America",
  "HND", "Latin America",
  "MEX", "Latin America",
  "PRY", "Latin America",

  # Asia
  "VNM", "Asia",
  "THA", "Asia",
  "IDN", "Asia",
  "CHN", "Asia",
  "IRN", "Asia",
  "MYS", "Asia",
  "KHM", "Asia",

  # Africa
  "DZA", "Africa",
  "COD", "Africa",
  "MAR", "Africa",
  "GAB", "Africa",
  "CMR", "Africa",
  "NGA", "Africa",

  # Oceania
  "AUS", "Oceania"
)


# Check for unmatched countries
unmatched_country <- country_summary %>%
  distinct(Country) %>%
  anti_join(
    country_region,
    by = "Country"
  )

if (nrow(unmatched_country) > 0) {
  cat("\n以下国家没有匹配到大洲，请补充 country_region：\n")
  print(unmatched_country)
  stop("存在未匹配大洲的国家。")
}


# Labels and ordering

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

region_order <- c(
  "Africa",
  "Asia",
  "Latin America",
  "Oceania"
)

country_summary_region <- country_summary %>%
  left_join(
    country_region,
    by = "Country"
  ) %>%
  mutate(
    Region = factor(
      Region,
      levels = region_order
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
    ),

    IPL_status = factor(
      IPL_status,
      levels = c(
        "Non-IPL",
        "IPL"
      )
    )
  )


write_excel_csv(
  country_summary_region,
  file.path(
    out_dir,
    "00_国家级结果_添加大洲字段.csv"
  )
)


# 6. Continent-level summary with equal country weights
# Country-level proportions are calculated first;
# then countries are averaged within each region.
# This prevents countries with many grid cells from dominating the result.

regional_summary <- country_summary_region %>%
  group_by(
    Region,
    Trajectory,
    Trajectory_label,
    IPL_status
  ) %>%
  summarise(
    n_country = n_distinct(Country),

    total_grid = sum(
      n_grid,
      na.rm = TRUE
    ),

    mean_nonzero_cpi_share = mean(
      share_nonzero_cpi,
      na.rm = TRUE
    ),

    median_nonzero_cpi_share = median(
      share_nonzero_cpi,
      na.rm = TRUE
    ),

    sd_nonzero_cpi_share = sd(
      share_nonzero_cpi,
      na.rm = TRUE
    ),

    se_nonzero_cpi_share =
      sd_nonzero_cpi_share / sqrt(n_country),

    ci_low_nonzero = pmax(
      0,
      mean_nonzero_cpi_share -
        1.96 * se_nonzero_cpi_share
    ),

    ci_high_nonzero = pmin(
      1,
      mean_nonzero_cpi_share +
        1.96 * se_nonzero_cpi_share
    ),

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

    ci_low_high = pmax(
      0,
      mean_high_cpi_share -
        1.96 * se_high_cpi_share
    ),

    ci_high_high = pmin(
      1,
      mean_high_cpi_share +
        1.96 * se_high_cpi_share
    ),

    .groups = "drop"
  ) %>%
  mutate(
    # If a region has only one country, SD and CI are NA;
    # keep the mean and do not interpret an error bar.
    ci_low_nonzero = ifelse(
      n_country < 2,
      NA_real_,
      ci_low_nonzero
    ),

    ci_high_nonzero = ifelse(
      n_country < 2,
      NA_real_,
      ci_high_nonzero
    ),

    ci_low_high = ifelse(
      n_country < 2,
      NA_real_,
      ci_low_high
    ),

    ci_high_high = ifelse(
      n_country < 2,
      NA_real_,
      ci_high_high
    )
  )

write_excel_csv(
  regional_summary,
  file.path(
    out_dir,
    "01_大洲尺度_各轨迹_IPL内外_CPI共现比例.csv"
  )
)


# Continent-level IPL - non-IPL differences

regional_difference <- regional_summary %>%
  select(
    Region,
    Trajectory,
    Trajectory_label,
    IPL_status,
    n_country,
    mean_nonzero_cpi_share,
    mean_high_cpi_share
  ) %>%
  pivot_wider(
    names_from = IPL_status,
    values_from = c(
      n_country,
      mean_nonzero_cpi_share,
      mean_high_cpi_share
    )
  ) %>%
  mutate(
    diff_nonzero_IPL_minus_nonIPL =
      mean_nonzero_cpi_share_IPL -
      `mean_nonzero_cpi_share_Non-IPL`,

    diff_high_IPL_minus_nonIPL =
      mean_high_cpi_share_IPL -
      `mean_high_cpi_share_Non-IPL`
  )

write_excel_csv(
  regional_difference,
  file.path(
    out_dir,
    "02_大洲尺度_IPL减nonIPL_CPI共现差值.csv"
  )
)


# 8. Identify the trajectory with the highest high-CPI share in each region

regional_top_high <- regional_summary %>%
  group_by(
    Region,
    IPL_status
  ) %>%
  arrange(
    desc(mean_high_cpi_share),
    .by_group = TRUE
  ) %>%
  mutate(
    rank_high = row_number()
  ) %>%
  ungroup() %>%
  filter(
    rank_high == 1
  )

write_excel_csv(
  regional_top_high,
  file.path(
    out_dir,
    "03_各大洲_IPL和nonIPL_highCPI最高轨迹.csv"
  )
)


# Build long-format plotting data

regional_long <- regional_summary %>%
  select(
    Region,
    Trajectory,
    Trajectory_label,
    IPL_status,
    n_country,
    mean_nonzero_cpi_share,
    ci_low_nonzero,
    ci_high_nonzero,
    mean_high_cpi_share,
    ci_low_high,
    ci_high_high
  ) %>%
  pivot_longer(
    cols = c(
      mean_nonzero_cpi_share,
      mean_high_cpi_share
    ),
    names_to = "Metric",
    values_to = "Share"
  ) %>%
  mutate(
    ci_low = case_when(
      Metric == "mean_nonzero_cpi_share" ~ ci_low_nonzero,
      Metric == "mean_high_cpi_share"    ~ ci_low_high,
      TRUE ~ NA_real_
    ),

    ci_high = case_when(
      Metric == "mean_nonzero_cpi_share" ~ ci_high_nonzero,
      Metric == "mean_high_cpi_share"    ~ ci_high_high,
      TRUE ~ NA_real_
    ),

    Metric = recode(
      Metric,
      "mean_nonzero_cpi_share" = "Any non-zero CPI",
      "mean_high_cpi_share"    = "High CPI"
    ),

    Metric = factor(
      Metric,
      levels = c(
        "Any non-zero CPI",
        "High CPI"
      )
    )
  )


# 10. Point-and-line plot: continent-level IPL vs non-IPL

status_cols <- c(
  "Non-IPL" = "#B8C2CC",
  "IPL"     = "#355C7D"
)

x_offset <- c(
  "Non-IPL" = -0.12,
  "IPL"     =  0.12
)

regional_long <- regional_long %>%
  mutate(
    x_num = as.numeric(Trajectory_label),

    x_plot = x_num + ifelse(
      IPL_status == "Non-IPL",
      x_offset["Non-IPL"],
      x_offset["IPL"]
    )
  )

regional_pair_df <- regional_long %>%
  select(
    Region,
    Metric,
    Trajectory_label,
    IPL_status,
    Share
  ) %>%
  pivot_wider(
    names_from = IPL_status,
    values_from = Share
  ) %>%
  filter(
    !is.na(`Non-IPL`),
    !is.na(IPL)
  ) %>%
  mutate(
    x_num = as.numeric(Trajectory_label),
    x_nonipl = x_num + x_offset["Non-IPL"],
    x_ipl    = x_num + x_offset["IPL"]
  )


p_region_cpi <- ggplot() +

  geom_segment(
    data = regional_pair_df,
    aes(
      x = x_nonipl,
      xend = x_ipl,
      y = `Non-IPL`,
      yend = IPL
    ),
    color = "#8A8A8A",
    linewidth = 0.40,
    alpha = 0.65
  ) +

  geom_errorbar(
    data = regional_long %>%
      filter(!is.na(ci_low), !is.na(ci_high)),
    aes(
      x = x_plot,
      ymin = ci_low,
      ymax = ci_high,
      color = IPL_status
    ),
    width = 0.04,
    linewidth = 0.45,
    show.legend = FALSE
  ) +

  geom_point(
    data = regional_long,
    aes(
      x = x_plot,
      y = Share,
      fill = IPL_status
    ),
    shape = 21,
    size = 2.7,
    stroke = 0.45,
    color = "white"
  ) +

  facet_grid(
    Metric ~ Region
  ) +

  scale_fill_manual(
    values = status_cols,
    name = NULL
  ) +

  scale_color_manual(
    values = status_cols,
    name = NULL
  ) +

  scale_x_continuous(
    breaks = 1:4,
    labels = levels(regional_long$Trajectory_label)
  ) +

  scale_y_continuous(
    labels = percent_format(
      accuracy = 1
    ),
    limits = c(0, 1.05),
    expand = expansion(
      mult = c(0, 0.02)
    )
  ) +

  labs(
    x = NULL,
    y = "Regional mean CPI co-occurrence"
  ) +

  theme_minimal(
    base_size = 7.5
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
      linewidth = 0.25
    ),

    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      color = "black",
      size = 6.6
    ),

    axis.text.y = element_text(
      color = "black",
      size = 6.8
    ),

    axis.title.y = element_text(
      color = "black",
      size = 7.4
    ),

    strip.text = element_text(
      color = "black",
      size = 7.3
    ),

    legend.position = "top",

    legend.text = element_text(
      color = "black",
      size = 7
    ),

    legend.key = element_blank(),

    plot.background = element_rect(
      fill = "white",
      color = NA
    ),

    panel.background = element_rect(
      fill = "white",
      color = NA
    )
  )

print(p_region_cpi)


ggsave(
  filename = file.path(
    out_dir,
    "04_大洲尺度_CPI空间共现_IPL_vs_nonIPL_点线图.pdf"
  ),
  plot = p_region_cpi,
  width = 9.2,
  height = 5.2,
  units = "in",
  bg = "white"
)

ggsave(
  filename = file.path(
    out_dir,
    "04_大洲尺度_CPI空间共现_IPL_vs_nonIPL_点线图.png"
  ),
  plot = p_region_cpi,
  width = 9.2,
  height = 5.2,
  units = "in",
  dpi = 600,
  bg = "white"
)


# Generate result text

fmt_pct <- function(x, digits = 1) {
  ifelse(
    is.na(x),
    "NA",
    paste0(
      round(x * 100, digits),
      "%"
    )
  )
}

# Re-summarize with equal country weights for the overall statement.
global_summary <- country_summary %>%
  mutate(
    Trajectory_label = recode(
      as.character(Trajectory),
      !!!trajectory_label
    ),
    Trajectory_label = factor(
      Trajectory_label,
      levels = unname(
        trajectory_label[trajectory_order]
      )
    ),
    IPL_status = factor(
      IPL_status,
      levels = c("Non-IPL", "IPL")
    )
  ) %>%
  group_by(
    Trajectory,
    Trajectory_label,
    IPL_status
  ) %>%
  summarise(
    n_country = n_distinct(Country),

    mean_nonzero = mean(
      share_nonzero_cpi,
      na.rm = TRUE
    ),

    mean_high = mean(
      high_cpi_share,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

write_excel_csv(
  global_summary,
  file.path(
    out_dir,
    "05_全球国家等权汇总_供结果文字使用.csv"
  )
)

top_global_nonzero <- global_summary %>%
  group_by(IPL_status) %>%
  arrange(
    desc(mean_nonzero),
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup()

top_global_high <- global_summary %>%
  group_by(IPL_status) %>%
  arrange(
    desc(mean_high),
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup()

top_region_high <- regional_summary %>%
  group_by(
    Region,
    IPL_status
  ) %>%
  arrange(
    desc(mean_high_cpi_share),
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup()


# One-line summary for each region
region_sentences <- top_region_high %>%
  mutate(
    sentence = paste0(
      as.character(Region),
      " 中，",
      as.character(IPL_status),
      " 的 high-CPI 共现比例最高轨迹为 ",
      as.character(Trajectory_label),
      "（",
      fmt_pct(mean_high_cpi_share),
      "；n = ",
      n_country,
      " 个国家）。"
    )
  ) %>%
  pull(sentence)


# Build the overall result paragraph
result_text <- c(
  "大洲尺度 CPI 空间共现结果",
  "========================================",
  "",
  "在大洲尺度上，不同造林轨迹与 CPI 背景的空间共现表现出明显区域差异。总体上，任意非零 CPI 背景的共现比例高于 high-CPI 核心区共现比例，说明许多造林轨迹与已记录冲突压力背景存在空间接触，但真正落入最高冲突压力核心区的比例较低。",
  "",
  paste0(
    "在全球国家等权汇总中，Non-IPL 内任意非零 CPI 共现最高的轨迹为 ",
    top_global_nonzero %>%
      filter(IPL_status == "Non-IPL") %>%
      pull(Trajectory_label) %>%
      as.character(),
    "（",
    fmt_pct(
      top_global_nonzero %>%
        filter(IPL_status == "Non-IPL") %>%
        pull(mean_nonzero)
    ),
    "）；IPL 内任意非零 CPI 共现最高的轨迹为 ",
    top_global_nonzero %>%
      filter(IPL_status == "IPL") %>%
      pull(Trajectory_label) %>%
      as.character(),
    "（",
    fmt_pct(
      top_global_nonzero %>%
        filter(IPL_status == "IPL") %>%
        pull(mean_nonzero)
    ),
    "）。"
  ),
  "",
  paste0(
    "对于 high-CPI 核心区，Non-IPL 内共现比例最高的轨迹为 ",
    top_global_high %>%
      filter(IPL_status == "Non-IPL") %>%
      pull(Trajectory_label) %>%
      as.character(),
    "（",
    fmt_pct(
      top_global_high %>%
        filter(IPL_status == "Non-IPL") %>%
        pull(mean_high)
    ),
    "）；IPL 内共现比例最高的轨迹为 ",
    top_global_high %>%
      filter(IPL_status == "IPL") %>%
      pull(Trajectory_label) %>%
      as.character(),
    "（",
    fmt_pct(
      top_global_high %>%
        filter(IPL_status == "IPL") %>%
        pull(mean_high)
    ),
    "）。"
  ),
  "",
  "按大洲分组的结果如下：",
  region_sentences,
  "",
  "这些结果表明，CPI 共现并不是所有造林轨迹的普遍背景，而是在部分区域和部分反复性轨迹中更明显。该结果应解释为造林轨迹所处社会—治理背景的空间诊断，而不是 CPI 与造林轨迹之间的因果关系。"
)

writeLines(
  result_text,
  con = file.path(
    out_dir,
    "06_大洲尺度CPI共现结果_中文结果段落.txt"
  )
)

cat("\n============================================================\n")
cat("大洲尺度 CPI 共现结果已完成。\n")
cat("输出目录：\n")
cat(out_dir, "\n")
cat("============================================================\n")

cat("\n自动生成结果文字：\n")
cat(paste(result_text, collapse = "\n"))
