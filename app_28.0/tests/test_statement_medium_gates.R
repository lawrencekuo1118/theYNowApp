#!/usr/bin/env Rscript
# Statement medium gates:
# - valuation BS stock uses the annual column when a TPEx interim sits in front
# - a blank-cell stub is empty (not a 90-day cache hit, TPEx may refill)
# - cleaner re-normalize keeps Dividends as a data.frame
# Run: cd app_28.0 && YNOW_DEBUG_SKIP_PY=1 Rscript tests/test_statement_medium_gates.R
Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK:", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL:", label, "\n")
  }
}

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
setwd(app_dir)

suppressPackageStartupMessages({
  library(cachem)
  library(memoise)
})
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
}
if (!exists(".ynow_log", mode = "function")) {
  .ynow_log <<- function(...) invisible(NULL)
}

source("setup.R", local = TRUE, encoding = "UTF-8")
source("model_integrity.R", local = TRUE, encoding = "UTF-8")
source("tpex_financial.R", local = TRUE, encoding = "UTF-8")
source("web_crawler.R", local = TRUE, encoding = "UTF-8")

.stmt <- function(df) list(expanded = df, collapsed = df)

# Annual IS/CF plus a TPEx BS whose newest column is a 9/30 interim.
is_df <- data.frame(
  Breakdown = c("Total Revenue", "Net Income Common Stockholders"),
  `12/31/2024` = c(1000, 100),
  `12/31/2023` = c(900, 80),
  check.names = FALSE, stringsAsFactors = FALSE
)
cf_df <- data.frame(
  Breakdown = "Operating Cash Flow",
  `12/31/2024` = 50,
  `12/31/2023` = 40,
  check.names = FALSE, stringsAsFactors = FALSE
)
bs_df <- data.frame(
  Breakdown = c("Total Assets", "Common Stock Equity", "Stockholders Equity"),
  `09/30/2025` = c(40, 10, 10),
  `12/31/2024` = c(500, 200, 200),
  `12/31/2023` = c(400, 180, 180),
  check.names = FALSE, stringsAsFactors = FALSE
)
mixed <- list(
  "Income Statement" = .stmt(is_df),
  "Balance Sheet" = .stmt(bs_df),
  "Cash Flow" = .stmt(cf_df)
)
attr(mixed, "tpex_filled") <- "Balance Sheet"
attr(mixed, "financialCurrency") <- "TWD"
attr(mixed, "currency") <- "TWD"
src <- ynow_statement_source(mixed, "current_cache", "6488.TWO", "TWD")
ctx <- list(ticker = "6488.TWO", financial_currency = "TWD", quote_currency = "TWD")
sources <- list(src)

val_bs <- ynow_fiscal_history_frame(sources, "Balance Sheet", ctx, allow_interim = FALSE)
val_cols <- if (is.data.frame(val_bs) && ncol(val_bs) > 1L) names(val_bs)[-1] else character()
assets <- tryCatch(select_current_metric(val_bs, "Total Assets", "stock"), error = function(e) NA_real_)
equity <- tryCatch(common_stock_equity(val_bs), error = function(e) NA_real_)
check(
  "valuation BS drops the TPEx interim column",
  length(val_cols) >= 1L && !any(val_cols == "2025-09-30")
)
check(
  "valuation current assets are the year-end stock",
  is.finite(assets) && abs(assets - 500) < 1e-6
)
check(
  "valuation current equity is the year-end stock",
  is.finite(equity) && abs(equity - 200) < 1e-6
)
if (length(val_cols) >= 2L) {
  prior <- suppressWarnings(as.numeric(
    val_bs[val_bs[[1]] == "Total Assets", val_cols[2]]
  ))
  check(
    "valuation YoY asset pair is year-end over prior year-end",
    is.finite(prior) && abs(prior - 400) < 1e-6 && abs(assets - 500) < 1e-6
  )
} else {
  check("valuation YoY asset pair is year-end over prior year-end", FALSE)
}

kpi_bs <- ynow_fiscal_history_frame(sources, "Balance Sheet", ctx, allow_interim = TRUE)
kpi_assets <- tryCatch(select_current_metric(kpi_bs, "Total Assets", "stock"), error = function(e) NA_real_)
check(
  "KPI interim BS still surfaces the newest stock",
  is.finite(kpi_assets) && abs(kpi_assets - 40) < 1e-6
)

# Non-calendar fiscal year on an annual source stays the current stock.
fy_bs <- data.frame(
  Breakdown = c("Total Assets", "Common Stock Equity", "Stockholders Equity"),
  `09/30/2025` = c(77, 30, 30),
  `09/30/2024` = c(70, 28, 28),
  check.names = FALSE, stringsAsFactors = FALSE
)
fy_res <- list(
  "Income Statement" = .stmt(is_df),
  "Balance Sheet" = .stmt(fy_bs),
  "Cash Flow" = .stmt(cf_df)
)
attr(fy_res, "financialCurrency") <- "USD"
fy_src <- ynow_statement_source(fy_res, "cache", "AAPL", "USD")
fy_ctx <- list(ticker = "AAPL", financial_currency = "USD", quote_currency = "USD")
fy_val <- ynow_fiscal_history_frame(list(fy_src), "Balance Sheet", fy_ctx, allow_interim = FALSE)
fy_assets <- tryCatch(select_current_metric(fy_val, "Total Assets", "stock"), error = function(e) NA_real_)
check(
  "annual September year-end stays the current stock",
  is.finite(fy_assets) && abs(fy_assets - 77) < 1e-6
)

# Blank cells are not a published statement.
blank <- list(
  "Income Statement" = .stmt(data.frame(
    Breakdown = "Total Revenue", `12/31/2024` = "",
    check.names = FALSE, stringsAsFactors = FALSE
  )),
  "Balance Sheet" = .stmt(data.frame(
    Breakdown = "Total Assets", `12/31/2024` = "",
    check.names = FALSE, stringsAsFactors = FALSE
  )),
  "Cash Flow" = .stmt(data.frame(Breakdown = character(0), stringsAsFactors = FALSE))
)
check("blank-cell IS/BS stub counts as empty", isTRUE(financials_is_bs_cf_all_empty(blank)))
check(
  "blank-cell stub still asks for TPEx refill",
  isTRUE(should_try_tpex_financial_fallback("6488.TWO", blank))
)
real_is <- list(
  "Income Statement" = .stmt(data.frame(
    Breakdown = "Total Revenue", `12/31/2024` = "100",
    check.names = FALSE, stringsAsFactors = FALSE
  )),
  "Balance Sheet" = .stmt(data.frame(
    Breakdown = "Total Assets", `12/31/2024` = "500",
    check.names = FALSE, stringsAsFactors = FALSE
  )),
  "Cash Flow" = .stmt(data.frame(Breakdown = character(0), stringsAsFactors = FALSE))
)
check(
  "published numbers are not an empty stub",
  isFALSE(financials_is_bs_cf_all_empty(real_is)) &&
    isFALSE(should_try_tpex_financial_fallback("6488.TWO", real_is))
)

store <- new.env(parent = emptyenv())
ynow_market_cache_get <<- function(key, ttl) {
  if (exists(as.character(key)[1], envir = store, inherits = FALSE)) {
    get(as.character(key)[1], envir = store, inherits = FALSE)
  } else {
    NULL
  }
}
ynow_market_cache_put <<- function(key, tier, ticker, value) {
  assign(as.character(key)[1], value, envir = store)
  invisible(TRUE)
}
ynow_market_cache_ttl <<- function(tier) 86400
.ensure_python_scraper <<- function() TRUE
scrape_dividend_events <<- function(stock_code) NULL
scrape_calls <- 0L
scrape_all_financials <<- function(stock_code) {
  scrape_calls <<- scrape_calls + 1L
  blank
}

invisible(tryCatch(memoise::forget(.cached_scrape_financials_memo), error = function(e) NULL))
fetched <- .scrape_financials_uncached("6488.TWO")
check("blank stub is not written to the statement cache", !exists("stmt:6488.TWO", envir = store, inherits = FALSE))
check("blank stub still returns from the live fetch", !is.null(fetched) && identical(scrape_calls, 1L))

div <- data.frame(
  Breakdown = "Cash DPS By Ex Date",
  `12/31/2024` = 1.5,
  `12/31/2023` = 1.2,
  check.names = FALSE, stringsAsFactors = FALSE
)
cached <- real_is
cached$Dividends <- div
attr(cached, "financialCurrency") <- "USD"
attr(cached, "currency") <- "USD"
attr(cached, "statement_cleaner_version") <- NULL
assign("stmt:AAPL", cached, envir = store)
scrape_calls <- 0L
hit <- .scrape_financials_uncached("AAPL")
div_hit <- hit[["Dividends"]]
div_stored <- get("stmt:AAPL", envir = store)[["Dividends"]]
check("re-normalize does not live-scrape a statement hit", identical(scrape_calls, 0L))
check(
  "re-normalize keeps Dividends as a data.frame",
  is.data.frame(div_hit) && is.finite(suppressWarnings(as.numeric(div_hit[[2]][1]))) &&
    abs(as.numeric(div_hit[[2]][1]) - 1.5) < 1e-9
)
check(
  "re-normalize writes Dividends back, not an empty shell",
  is.data.frame(div_stored) && is.finite(suppressWarnings(as.numeric(div_stored[[2]][1]))) &&
    abs(as.numeric(div_stored[[2]][1]) - 1.5) < 1e-9
)

if (fail > 0L) {
  cat("FAILED:", fail, "checks\n")
  quit(status = 1L)
}
cat("PASS: statement medium gates\n")
