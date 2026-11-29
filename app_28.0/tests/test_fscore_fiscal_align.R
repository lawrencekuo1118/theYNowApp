#!/usr/bin/env Rscript
# F-Score must join IS / BS / CF on fiscal date. A partial TPEx fill can place
# one interim balance-sheet column ahead of the annual columns. Column position
# then pairs a 9-month asset base with full-year income and cash flow.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
source(file.path(app_dir, "setup.R"), local = FALSE)
source(file.path(app_dir, "ynow_index.R"), local = FALSE)
source(file.path(app_dir, "lab_im_bluechip_eval.R"), local = FALSE)

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

point <- function(fs, label) {
  hit <- which(as.character(fs$checklist[[1]]) == label)
  if (length(hit) != 1L) return(NA_character_)
  as.character(fs$checklist[[2]][hit])
}

# Annual economics: ROA and asset turnover do not improve (P3, P9 miss).
# Profitability, leverage, liquidity, and share count clear, so the annual
# total is 6. Quality flag (P4) is 1. Lab floor is 7 and the index floor is 8.
is_df <- data.frame(
  Breakdown = c("Total Revenue", "Gross Profit", "Net Income"),
  `12/31/2024` = c("100", "40", "10"),
  `12/31/2023` = c("100", "40", "30"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
cf_df <- data.frame(
  Breakdown = "Operating Cash Flow",
  `12/31/2024` = "40",
  `12/31/2023` = "20",
  check.names = FALSE,
  stringsAsFactors = FALSE
)
bs_rows <- c(
  "Total Assets", "Long Term Debt",
  "Total Current Assets", "Total Current Liabilities",
  "Ordinary Shares Number"
)
bs_annual <- data.frame(
  Breakdown = bs_rows,
  `12/31/2024` = c("500", "250", "80", "40", "100"),
  `12/31/2023` = c("400", "200", "60", "40", "100"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
# Newest non-Q4 column first, same shape as fetch_tpex_ticker_rows.
bs_mixed <- data.frame(
  Breakdown = bs_rows,
  `09/30/2025` = c("40", "20", "20", "8", "100"),
  `12/31/2024` = c("500", "250", "80", "40", "100"),
  `12/31/2023` = c("400", "200", "60", "40", "100"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

fs_annual <- compute_report_f_score(is_df, bs_annual, cf_df)
fs_mixed <- compute_report_f_score(is_df, bs_mixed, cf_df)
cat("annual total=", fs_annual$total,
    " mixed total=", fs_mixed$total, "\n", sep = "")
cat("annual P3=", point(fs_annual, "獲利性 (ROA 成長)"),
    " P9=", point(fs_annual, "效率 (資產週轉率提升)"), "\n", sep = "")
cat("mixed  P3=", point(fs_mixed, "獲利性 (ROA 成長)"),
    " P9=", point(fs_mixed, "效率 (資產週轉率提升)"), "\n", sep = "")

check("annual F-Score is 6 with ROA growth and turnover missed",
      identical(fs_annual$total, 6) &&
        identical(point(fs_annual, "獲利性 (ROA 成長)"), "未達標") &&
        identical(point(fs_annual, "效率 (資產週轉率提升)"), "未達標"))
check("interim BS column does not change the F-Score",
      identical(fs_mixed$total, fs_annual$total) &&
        identical(point(fs_mixed, "獲利性 (ROA 成長)"), "未達標") &&
        identical(point(fs_mixed, "效率 (資產週轉率提升)"), "未達標"))

q_annual <- lab_is_quality_stock(fs_annual$total, fs_annual$quality_flag)
q_mixed <- lab_is_quality_stock(fs_mixed$total, fs_mixed$quality_flag)
check("Lab quality gate follows the date-aligned score",
      isFALSE(q_annual) && identical(q_mixed, q_annual))

ix_annual <- ynow_index_screen_statements(is_df, bs_annual, cf_df)
ix_mixed <- ynow_index_screen_statements(is_df, bs_mixed, cf_df)
check("index F-Score follows the date-aligned score",
      identical(ix_mixed$f_score, ix_annual$f_score) &&
        identical(ix_mixed$f_score, 6))

# Audit shape: interim assets 40 and only the current year-end 500.
# Prior-year assets are absent, so ROA growth and turnover must not pass.
bs_partial <- data.frame(
  Breakdown = bs_rows,
  `09/30/2025` = c("40", "20", "20", "8", "100"),
  `12/31/2024` = c("500", "250", "80", "40", "100"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
fs_partial <- compute_report_f_score(is_df, bs_partial, cf_df)
cat("partial total=", fs_partial$total,
    " P3=", point(fs_partial, "獲利性 (ROA 成長)"),
    " P9=", point(fs_partial, "效率 (資產週轉率提升)"), "\n", sep = "")
check("partial TPEx BS does not score the interim column as a year",
      is.finite(fs_partial$total) && fs_partial$total < 8 &&
        identical(point(fs_partial, "獲利性 (ROA 成長)"), "未達標") &&
        identical(point(fs_partial, "效率 (資產週轉率提升)"), "未達標"))
check("partial TPEx BS does not clear the Lab quality floor",
      isFALSE(lab_is_quality_stock(fs_partial$total, fs_partial$quality_flag)))

if (fail > 0L) {
  cat("\n", fail, " failed\n", sep = "")
  quit(status = 1)
}
cat("\nAll F-Score fiscal-date checks passed.\n")
