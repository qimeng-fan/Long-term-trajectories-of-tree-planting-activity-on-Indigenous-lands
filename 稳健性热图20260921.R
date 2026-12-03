# ============================================================
# Supplementary robustness heatmap
#
# Purpose:
#   Examine how much the estimated IPL–other land difference
#   changes after changing learners or covariate specifications.
#
# Baseline:
#   Random forest + full controls
#
# Data:
#   1) 15_DML稳健性检验_相对基准模型比较.csv
#      -> alternative model specifications
#
#   2) 06d_DML可靠结果_剔除数值爆炸.csv
#      -> reliable baseline estimates
#
# Numerical stability:
#   Same filtering rule as 06d
#
# Figure:
#   Colour = change from reliable baseline, percentage points
#   ×      = sign reversal relative to baseline
# ============================================================


# ============================================================
# 1. Packages
# ============================================================

library(readr)
library(dplyr)
library(ggplot2)
library(countrycode)
library(scales)
library(svglite)
library(grid)


# ============================================================
# 2. Paths
# ============================================================

result_dir <- "D:/项目集/原住民土地上造林轨迹/结果输出"

output_dir <- "D:/项目集/原住民土地上造林轨迹/图像输出"


robust_file <- file.path(
  result_dir,
  "15_DML稳健性检验_相对基准模型比较.csv"
)


baseline_file <- file.path(
  result_dir,
  "06d_DML可靠结果_剔除数值爆炸.csv"
)


# ============================================================
# 3. Read files
# ============================================================

robust_raw <- read_csv(
  robust_file,
  show_col_types = FALSE
)

baseline_raw <- read_csv(
  baseline_file,
  show_col_types = FALSE
)


# ============================================================
# 4. Basic checks
# ============================================================

cat("\n========================================\n")
cat("ROBUSTNESS FILE COLUMNS\n")
cat("========================================\n")
print(names(robust_raw))


cat("\n========================================\n")
cat("06d BASELINE FILE COLUMNS\n")
cat("========================================\n")
print(names(baseline_raw))


cat("\n========================================\n")
cat("Learners\n")
cat("========================================\n")
print(unique(robust_raw$Learner))


cat("\n========================================\n")
cat("Control sets\n")
cat("========================================\n")
print(unique(robust_raw$Control_Set))


cat("\n========================================\n")
cat("Trajectories\n")
cat("========================================\n")
print(unique(robust_raw$Trajectory))


# ============================================================
# 5. Countries used in the figure
# ============================================================

keep_countries <- c(
  "CHN",
  "IDN",
  "THA",
  "VNM",
  "ARG",
  "AUS",
  "CMR",
  "COD",
  "DZA",
  "GAB",
  "HND",
  "IRN",
  "KHM",
  "MAR",
  "MEX",
  "NGA",
  "PAN",
  "VEN",
  "MYS",
  "PRY"
)


# ============================================================
# 6. Reliable baseline from 06d
# ============================================================

baseline_df <- baseline_raw %>%
  
  filter(
    Country %in% keep_countries
  ) %>%
  
  select(
    Country,
    Trajectory,
    ATE,
    SE,
    CI_low,
    CI_high
  ) %>%
  
  rename(
    Baseline_ATE = ATE,
    Baseline_SE = SE,
    Baseline_CI_low = CI_low,
    Baseline_CI_high = CI_high
  )


# ============================================================
# 7. Check baseline duplicates
# ============================================================

baseline_dup <- baseline_df %>%
  count(
    Country,
    Trajectory
  ) %>%
  filter(
    n > 1
  )


cat("\n========================================\n")
cat("Duplicated Country × Trajectory baseline rows\n")
cat("========================================\n")

print(
  baseline_dup,
  n = Inf
)


if (nrow(baseline_dup) > 0) {
  
  stop(
    paste0(
      "\n06d contains duplicated Country × Trajectory rows.\n",
      "Please check the baseline file before plotting."
    )
  )
}


# ============================================================
# 8. Apply the SAME 06d numerical-stability rule
#    to alternative specifications
# ============================================================

robust_checked <- robust_raw %>%
  
  filter(
    Country %in% keep_countries
  ) %>%
  
  # remove baseline itself
  filter(
    !(
      Learner == "random_forest" &
        Control_Set == "full_controls"
    )
  ) %>%
  
  mutate(
    
    unstable_numeric =
      
      !is.finite(ATE) |
      !is.finite(SE) |
      !is.finite(CI_low) |
      !is.finite(CI_high) |
      
      abs(ATE) > 1 |
      
      SE > 1 |
      
      abs(CI_low) > 5 |
      abs(CI_high) > 5
  )


# ============================================================
# 9. Report removed unstable results
# ============================================================

cat("\n========================================\n")
cat("06d numerical-stability screening\n")
cat("========================================\n")

cat(
  "Alternative rows before filtering:",
  nrow(robust_checked),
  "\n"
)

cat(
  "Numerically unstable rows:",
  sum(
    robust_checked$unstable_numeric,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Alternative rows retained:",
  sum(
    !robust_checked$unstable_numeric,
    na.rm = TRUE
  ),
  "\n"
)


cat("\n========================================\n")
cat("Removed alternative estimates\n")
cat("========================================\n")


print(
  robust_checked %>%
    
    filter(
      unstable_numeric
    ) %>%
    
    select(
      Country,
      Trajectory,
      Learner,
      Control_Set,
      ATE,
      SE,
      CI_low,
      CI_high
    ) %>%
    
    arrange(
      Country,
      Trajectory,
      Learner,
      Control_Set
    ),
  
  n = Inf
)


# ============================================================
# 10. Keep reliable alternatives only
# ============================================================

robust_clean <- robust_checked %>%
  
  filter(
    !unstable_numeric
  ) %>%
  
  # Remove old baseline comparison variables.
  # They will be reconstructed from reliable 06d results.
  select(
    -any_of(
      c(
        "Baseline_ATE",
        "Baseline_SE",
        "Baseline_P",
        "Baseline_CI_low",
        "Baseline_CI_high",
        "ATE_diff_from_RF_full",
        "same_sign_as_RF_full"
      )
    )
  )


# ============================================================
# 11. Join reliable baseline
# ============================================================

robust_joined <- robust_clean %>%
  
  inner_join(
    baseline_df,
    by = c(
      "Country",
      "Trajectory"
    )
  )


cat("\n========================================\n")
cat("Reliable baseline join\n")
cat("========================================\n")

cat(
  "Rows before baseline join:",
  nrow(robust_clean),
  "\n"
)

cat(
  "Rows after baseline join:",
  nrow(robust_joined),
  "\n"
)

cat(
  "Rows without reliable baseline:",
  nrow(robust_clean) - nrow(robust_joined),
  "\n"
)


# ============================================================
# 12. Recalculate change from reliable baseline
# ============================================================

robust_joined <- robust_joined %>%
  
  mutate(
    
    # Alternative - baseline
    ATE_diff_reliable =
      ATE - Baseline_ATE,
    
    # Convert to percentage points
    Effect_change_pp =
      ATE_diff_reliable * 100,
    
    
    # Direction compared with baseline
    Same_direction =
      case_when(
        
        is.na(ATE) |
          is.na(Baseline_ATE) ~ NA,
        
        ATE == 0 |
          Baseline_ATE == 0 ~ NA,
        
        sign(ATE) ==
          sign(Baseline_ATE) ~ TRUE,
        
        TRUE ~ FALSE
      ),
    
    # TRUE = sign changed relative to baseline
    Sign_flip =
      Same_direction == FALSE
  )


# ============================================================
# 13. Check final effect changes
# ============================================================

cat("\n========================================\n")
cat("Effect-change range after filtering\n")
cat("(percentage points)\n")
cat("========================================\n")

print(
  summary(
    robust_joined$Effect_change_pp
  )
)


cat("\nLargest absolute changes:\n")

print(
  robust_joined %>%
    
    arrange(
      desc(
        abs(
          Effect_change_pp
        )
      )
    ) %>%
    
    select(
      Country,
      Trajectory,
      Learner,
      Control_Set,
      Baseline_ATE,
      ATE,
      Effect_change_pp
    ) %>%
    
    head(20),
  
  n = 20
)


# ============================================================
# 14. Prepare plotting labels
# ============================================================

plot_df <- robust_joined %>%
  
  mutate(
    
    # --------------------------------------------------------
    # Country names
    # --------------------------------------------------------
    
    Country_name =
      countrycode(
        Country,
        origin = "iso3c",
        destination = "country.name"
      ),
    
    Country_name =
      ifelse(
        Country == "COD",
        "DR Congo",
        Country_name
      ),
    
    
    # --------------------------------------------------------
    # Trajectory labels
    # --------------------------------------------------------
    
    Trajectory_label =
      case_when(
        
        Trajectory == "recurrent_hot" ~
          "Recurrent hot",
        
        Trajectory == "recurrent_cold" ~
          "Recurrent cold",
        
        Trajectory == "longterm_cold" ~
          "Long-term cold",
        
        Trajectory == "no_clear" ~
          "No clear pattern",
        
        TRUE ~ Trajectory
      ),
    
    
    # --------------------------------------------------------
    # Human-readable specification labels
    # Three lines for better spacing
    # --------------------------------------------------------
    
    Specification =
      case_when(
        
        Learner == "random_forest" &
          Control_Set == "no_night" ~
          "Random forest\nwithout\nnight-time lights",
        
        Learner == "random_forest" &
          Control_Set == "no_climate" ~
          "Random forest\nwithout\nclimate variables",
        
        Learner == "lasso" &
          Control_Set == "full_controls" ~
          "LASSO\nwith all\ncovariates",
        
        Learner == "lasso" &
          Control_Set == "no_night" ~
          "LASSO\nwithout\nnight-time lights",
        
        Learner == "lasso" &
          Control_Set == "no_climate" ~
          "LASSO\nwithout\nclimate variables",
        
        Learner == "linear" &
          Control_Set == "full_controls" ~
          "Linear/logistic\nwith all\ncovariates",
        
        Learner == "linear" &
          Control_Set == "no_night" ~
          "Linear/logistic\nwithout\nnight-time lights",
        
        Learner == "linear" &
          Control_Set == "no_climate" ~
          "Linear/logistic\nwithout\nclimate variables",
        
        TRUE ~
          paste(
            Learner,
            Control_Set
          )
      )
  )


# ============================================================
# 15. Country order
# ============================================================

country_order <- c(
  "China",
  "Indonesia",
  "Thailand",
  "Vietnam",
  "Argentina",
  "Australia",
  "Cameroon",
  "DR Congo",
  "Algeria",
  "Gabon",
  "Honduras",
  "Iran",
  "Cambodia",
  "Morocco",
  "Mexico",
  "Nigeria",
  "Panama",
  "Venezuela",
  "Malaysia",
  "Paraguay"
)


plot_df$Country_name <- factor(
  plot_df$Country_name,
  levels = rev(
    country_order
  )
)


# ============================================================
# 16. Specification order
# ============================================================

spec_order <- c(
  
  "Random forest\nwithout\nnight-time lights",
  
  "Random forest\nwithout\nclimate variables",
  
  "LASSO\nwith all\ncovariates",
  
  "LASSO\nwithout\nnight-time lights",
  
  "LASSO\nwithout\nclimate variables",
  
  "Linear/logistic\nwith all\ncovariates",
  
  "Linear/logistic\nwithout\nnight-time lights",
  
  "Linear/logistic\nwithout\nclimate variables"
)


plot_df$Specification <- factor(
  plot_df$Specification,
  levels = spec_order
)


# ============================================================
# 17. Trajectory order
# ============================================================

trajectory_order <- c(
  "Recurrent hot",
  "Recurrent cold",
  "Long-term cold",
  "No clear pattern"
)


plot_df$Trajectory_label <- factor(
  plot_df$Trajectory_label,
  levels = trajectory_order
)


# ============================================================
# 18. Final data checks
# ============================================================

cat("\n========================================\n")
cat("Specification counts\n")
cat("========================================\n")

print(
  plot_df %>%
    count(
      Specification
    )
)


cat("\n========================================\n")
cat("Direction changes\n")
cat("========================================\n")

print(
  table(
    plot_df$Sign_flip,
    useNA = "ifany"
  )
)


# ============================================================
# 19. Symmetric colour range
# ============================================================

fill_limit <- max(
  abs(
    plot_df$Effect_change_pp
  ),
  na.rm = TRUE
)


# Round colour-scale endpoint upward
# to the next multiple of 10
legend_limit <- ceiling(
  fill_limit / 10
) * 10


cat(
  "\nActual maximum absolute change:",
  fill_limit,
  "percentage points\n"
)

cat(
  "Displayed colour range:",
  -legend_limit,
  "to",
  legend_limit,
  "percentage points\n"
)


# ============================================================
# 20. Heatmap
# ============================================================

p <- ggplot(
  plot_df,
  aes(
    x = Specification,
    y = Country_name,
    fill = Effect_change_pp
  )
) +
  
  # ----------------------------------------------------------
# Heatmap cells
# ----------------------------------------------------------

geom_tile(
  colour = "white",
  linewidth = 0.35
) +
  
  
  # ----------------------------------------------------------
# × = sign reversal relative to baseline
# ----------------------------------------------------------

geom_text(
  data = plot_df %>%
    filter(
      Sign_flip
    ),
  
  aes(
    label = "×"
  ),
  
  colour = "black",
  size = 3.0,
  fontface = "bold"
) +
  
  
  # ----------------------------------------------------------
# Four trajectory panels
# ----------------------------------------------------------

facet_wrap(
  ~ Trajectory_label,
  ncol = 2
) +
  
  
  # ----------------------------------------------------------
# Diverging colour scale
#
# Blue  = lower estimate than baseline
# White = little/no change
# Red   = higher estimate than baseline
#
# Only three labels:
# lower endpoint, zero, upper endpoint
# ----------------------------------------------------------

scale_fill_gradient2(
  
  low = "#2166AC",
  
  mid = "#FFFFFF",
  
  high = "#B2182B",
  
  midpoint = 0,
  
  limits = c(
    -legend_limit,
    legend_limit
  ),
  
  breaks = c(
    -legend_limit,
    0,
    legend_limit
  ),
  
  labels = c(
    paste0("-", legend_limit),
    "0",
    as.character(legend_limit)
  ),
  
  oob = squish,
  
  name =
    "Change from baseline\n(percentage points)",
  
  guide = guide_colourbar(
    
    # border around colour bar
    frame.colour = "black",
    frame.linewidth = 0.45,
    
    # three visible tick marks
    ticks = TRUE,
    ticks.colour = "black",
    ticks.linewidth = 0.4,
    
    # colour-bar dimensions
    barwidth = grid::unit(
      4.5,
      "mm"
    ),
    
    barheight = grid::unit(
      38,
      "mm"
    ),
    
    title.position = "top",
    
    title.hjust = 0.5
  )
) +
  
  
  # ----------------------------------------------------------
# Axis titles
# ----------------------------------------------------------

labs(
  x = NULL,
  y = NULL
) +
  
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_bw(
  base_size = 8
) +
  
  theme(
    
    # no internal panel grid
    panel.grid =
      element_blank(),
    
    
    # thin black border around each panel
    panel.border =
      element_rect(
        colour = "black",
        fill = NA,
        linewidth = 0.35
      ),
    
    
    # trajectory labels
    strip.background =
      element_blank(),
    
    strip.text =
      element_text(
        size = 8.5,
        face = "bold",
        margin = margin(
          b = 4
        )
      ),
    
    
    # --------------------------------------------------------
    # X-axis labels
    # Move farther away from heatmap
    # --------------------------------------------------------
    
    axis.text.x =
      element_text(
        size = 7,
        colour = "black",
        lineheight = 0.92,
        hjust = 0.5,
        vjust = 1,
        margin = margin(
          t = 14
        )
      ),
    
    
    # country labels
    axis.text.y =
      element_text(
        size = 7,
        colour = "black"
      ),
    
    
    # no axis tick marks needed
    axis.ticks.x =
      element_blank(),
    
    
    # legend title
    legend.title =
      element_text(
        size = 7.5,
        lineheight = 0.95
      ),
    
    legend.text =
      element_text(
        size = 7,
        colour = "black"
      ),
    
    
    # space between legend and figure
    legend.box.spacing =
      grid::unit(
        5,
        "pt"
      ),
    
    
    # space between four panels
    panel.spacing =
      grid::unit(
        13,
        "pt"
      ),
    
    
    # extra space at bottom for 3-line labels
    plot.margin =
      margin(
        t = 8,
        r = 14,
        b = 34,
        l = 8
      )
  )


# ============================================================
# 21. Preview
# ============================================================

print(p)


# ============================================================
# 22. Save
# ============================================================

output_name <- paste0(
  "2_DML稳健性_效应变化热图_最终加宽色轴版_",
  "DML robustness effect-change heatmap wide colourbar_",
  "20260921"
)


# PDF
ggsave(
  filename = file.path(
    output_dir,
    paste0(
      output_name,
      ".pdf"
    )
  ),
  
  plot = p,
  
  device = cairo_pdf,
  
  width = 13.5,
  
  height = 9.3,
  
  units = "in"
)


# SVG
ggsave(
  filename = file.path(
    output_dir,
    paste0(
      output_name,
      ".svg"
    )
  ),
  
  plot = p,
  
  device = svglite::svglite,
  
  width = 13.5,
  
  height = 9.3,
  
  units = "in"
)


cat(
  "\nSaved to:\n",
  output_dir,
  "\n"
)