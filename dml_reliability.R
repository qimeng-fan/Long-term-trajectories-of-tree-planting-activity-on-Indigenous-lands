# Numerical reliability check for successful DML estimates

if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

library(dplyr)
library(readr)

infile <- file.path(
  results_dir,
  "06_DML成功结果_IPL对各轨迹出现概率影响.csv"
)

if (!file.exists(infile)) {
  stop("Missing successful DML results: ", infile)
}

dml_success <- read_csv(
  infile,
  show_col_types = FALSE
)

required_cols <- c(
  "ATE", "SE", "CI_low", "CI_high",
  "N_y1", "N_y0", "N_IPL", "N_nonIPL",
  "N_y1_IPL", "N_y1_nonIPL", "N_y0_IPL", "N_y0_nonIPL"
)

missing_cols <- setdiff(required_cols, names(dml_success))
if (length(missing_cols) > 0) {
  stop("Missing columns: ", paste(missing_cols, collapse = ", "))
}

dml_checked <- dml_success %>%
  mutate(
    min_4cell = pmin(
      N_y1_IPL,
      N_y1_nonIPL,
      N_y0_IPL,
      N_y0_nonIPL
    ),

    # Hard reliability filter: numerical instability only.
    unstable_numeric =
      !is.finite(ATE) |
      !is.finite(SE) |
      !is.finite(CI_low) |
      !is.finite(CI_high) |
      abs(ATE) > 1 |
      SE > 1 |
      abs(CI_low) > 5 |
      abs(CI_high) > 5,

    # Diagnostic flag only; this does not remove an estimate from 06d.
    weak_support =
      min_4cell < 20 |
      N_IPL < 100 |
      N_nonIPL < 100 |
      N_y1 < 100 |
      N_y0 < 100
  )

# 留一个完整诊断表，方便以后核对。
write_excel_csv(
  dml_checked,
  file.path(results_dir, "06c_DML数值稳定性诊断.csv")
)

dml_reliable <- dml_checked %>%
  filter(!unstable_numeric)

write_excel_csv(
  dml_reliable,
  file.path(results_dir, "06d_DML可靠结果_剔除数值爆炸.csv")
)

cat("\nSuccessful DML estimates: ", nrow(dml_checked), "\n", sep = "")
cat("Excluded as numerically unstable: ", sum(dml_checked$unstable_numeric), "\n", sep = "")
cat("Reliable estimates retained: ", nrow(dml_reliable), "\n", sep = "")
