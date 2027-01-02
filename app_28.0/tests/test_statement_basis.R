#!/usr/bin/env Rscript
# Statement basis labels: annual vs cumulative, currency, unit, source.
# Run: YNOW_DEBUG_SKIP_PY=1 Rscript app_28.0/tests/test_statement_basis.R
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

`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x

source("market_profile.R", local = TRUE, encoding = "UTF-8")
source("ui_locale.R", local = TRUE, encoding = "UTF-8")
source("fs_locale_zh_tw.R", local = TRUE, encoding = "UTF-8")
source("statement_basis.R", local = TRUE, encoding = "UTF-8")
source("setup.R", local = TRUE, encoding = "UTF-8")
source("setup_fs.R", local = TRUE, encoding = "UTF-8")
source("model_integrity.R", local = TRUE, encoding = "UTF-8")

yahoo_is <- data.frame(
  Breakdown = c("Total Revenue", "Net Income", "Basic EPS"),
  `2024-12-31` = c(1000, 120, 1.2),
  `2023-12-31` = c(900, 100, 1.0),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
yahoo_bs <- data.frame(
  Breakdown = c("Total Assets", "Stockholders Equity"),
  `2024-12-31` = c(5000, 2000),
  `2023-12-31` = c(4800, 1900),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
yahoo_cf <- data.frame(
  Breakdown = c("Operating Cash Flow", "Free Cash Flow"),
  `2024-12-31` = c(200, 80),
  `2023-12-31` = c(180, 70),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

yahoo <- list(
  "Income Statement" = list(collapsed = yahoo_is, expanded = yahoo_is),
  "Balance Sheet" = list(collapsed = yahoo_bs, expanded = yahoo_bs),
  "Cash Flow" = list(collapsed = yahoo_cf, expanded = yahoo_cf)
)
attr(yahoo, "financialCurrency") <- "USD"

yahoo_basis <- ynow_statement_basis(
  "company_income",
  scraped = yahoo,
  collapsed = yahoo_is,
  currency = "USD",
  market_mode = "US"
)
check("Yahoo annual Company IS period_kind annual", identical(yahoo_basis$period_kind, "annual"))
check("Yahoo annual Company IS source yahoo", identical(yahoo_basis$source, "yahoo"))
check("Yahoo annual Company IS surface", identical(yahoo_basis$surface, "company_income"))
check("Yahoo annual Company IS currency USD", identical(yahoo_basis$currency, "USD"))
check("Yahoo annual Company IS unit full", identical(yahoo_basis$unit, "full"))
check("Yahoo annual Company consolidation unstated", identical(yahoo_basis$consolidation, "unstated"))
check("Yahoo annual Company interim_excluded FALSE", isFALSE(yahoo_basis$interim_excluded))

en_yahoo <- ynow_statement_basis_text(yahoo_basis, "en")
zh_yahoo <- ynow_statement_basis_text(yahoo_basis, "zh-TW")
check("en Yahoo label has Annual", grepl("Annual", en_yahoo, fixed = TRUE))
check("en Yahoo label has Currency USD", grepl("Currency USD", en_yahoo, fixed = TRUE))
check("en Yahoo label shows rendered unit USD", grepl("Unit USD", en_yahoo, fixed = TRUE))
check("en Yahoo label has Source Yahoo", grepl("Source Yahoo", en_yahoo, fixed = TRUE))
check("en Yahoo label omits unstated consolidation", !grepl("Consolidation unstated", en_yahoo, fixed = TRUE))
check("zh-TW Yahoo label has 年報", grepl("年報", zh_yahoo, fixed = TRUE))
check("zh-TW Yahoo label has 幣別", grepl("幣別", zh_yahoo, fixed = TRUE))
check("zh-TW Yahoo label shows rendered unit USD", grepl("單位 USD", zh_yahoo, fixed = TRUE))
check("zh-TW Yahoo label has 來源", grepl("來源", zh_yahoo, fixed = TRUE))
check("zh-TW Yahoo label omits 合併或個體未標示", !grepl("合併或個體未標示", zh_yahoo, fixed = TRUE))
check("zh-TW label does not use 口徑", !grepl("口徑", zh_yahoo, fixed = TRUE))

tw_yahoo_basis <- ynow_statement_basis(
  "company_income",
  scraped = yahoo,
  collapsed = yahoo_is,
  currency = "TWD",
  market_mode = "TW"
)
check("TW Company IS unit thousands", identical(tw_yahoo_basis$unit, "thousands"))
zh_tw_yahoo <- ynow_statement_basis_text(tw_yahoo_basis, "zh-TW")
en_tw_yahoo <- ynow_statement_basis_text(tw_yahoo_basis, "en")
check("zh-TW TW Company label folds thousands caption", grepl("單位 TWD 仟元", zh_tw_yahoo, fixed = TRUE))
check(
  "zh-TW TW Company label keeps EPS/shares/tax-rate exception",
  grepl("每股盈餘、股數、稅率等除外", zh_tw_yahoo, fixed = TRUE)
)
check("en TW Company label folds thousands caption", grepl("Unit TWD thousands", en_tw_yahoo, fixed = TRUE))
check(
  "en TW Company label keeps EPS/shares/tax-rate exception",
  grepl("except EPS, share counts, tax rates", en_tw_yahoo, fixed = TRUE)
)

tpex_is <- data.frame(
  Breakdown = c("Total Revenue", "Net Income", "Basic EPS"),
  `09/30/2026` = c(293243000, 13413000, 0.53),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
tpex_bs <- data.frame(
  Breakdown = c("Total Assets", "Stockholders Equity"),
  `09/30/2026` = c(1366621130.67, 1024965848),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
empty_cf <- data.frame(Breakdown = character(0), stringsAsFactors = FALSE)
tpex <- list(
  "Income Statement" = list(collapsed = tpex_is, expanded = tpex_is),
  "Balance Sheet" = list(collapsed = tpex_bs, expanded = tpex_bs),
  "Cash Flow" = list(collapsed = empty_cf, expanded = empty_cf)
)
attr(tpex, "tpex_filled") <- c("Income Statement", "Balance Sheet")
attr(tpex, "financialCurrency") <- "TWD"

tpex_is_basis <- ynow_statement_basis(
  "company_income",
  scraped = tpex,
  collapsed = tpex_is,
  currency = "TWD",
  market_mode = "TW"
)
check("TPEx-filled Company IS period_kind cumulative", identical(tpex_is_basis$period_kind, "cumulative"))
check("TPEx-filled Company IS source tpex_summary", identical(tpex_is_basis$source, "tpex_summary"))
check("TPEx-filled Company IS unit thousands", identical(tpex_is_basis$unit, "thousands"))
en_tpex <- ynow_statement_basis_text(tpex_is_basis, "en")
zh_tpex <- ynow_statement_basis_text(tpex_is_basis, "zh-TW")
check("en TPEx label has Cumulative", grepl("Cumulative", en_tpex, fixed = TRUE))
check("en TPEx label has Source TPEx summary", grepl("Source TPEx summary", en_tpex, fixed = TRUE))
check("en TPEx Company label shows thousands unit", grepl("Unit TWD thousands", en_tpex, fixed = TRUE))
check("zh-TW TPEx label has 累計", grepl("累計", zh_tpex, fixed = TRUE))
check("zh-TW TPEx label has 來源 櫃買財務資料簡報", grepl("櫃買財務資料簡報", zh_tpex, fixed = TRUE))
check("zh-TW TPEx label has 仟元", grepl("仟元", zh_tpex, fixed = TRUE))
check(
  "zh-TW TPEx label keeps EPS/shares/tax-rate exception",
  grepl("每股盈餘、股數、稅率等除外", zh_tpex, fixed = TRUE)
)
check("zh-TW TPEx label omits 合併或個體未標示", !grepl("合併或個體未標示", zh_tpex, fixed = TRUE))

src <- ynow_statement_source(tpex, "current_cache", "7772.TWO", "TWD")
ctx <- list(ticker = "7772.TWO", financial_currency = "TWD", quote_currency = "TWD")
ynow_is <- ynow_fiscal_history_frame(list(src), "Income Statement", ctx, allow_interim = FALSE)
ynow_bs <- ynow_fiscal_history_frame(list(src), "Balance Sheet", ctx, allow_interim = FALSE)
ynow_cf <- ynow_fiscal_history_frame(list(src), "Cash Flow", ctx, allow_interim = FALSE)
ynow_tpex <- ynow_statement_basis(
  "ynow",
  scraped = tpex,
  ynow_is = ynow_is,
  ynow_bs = ynow_bs,
  ynow_cf = ynow_cf,
  currency = "TWD",
  market_mode = "TW"
)
check("YNOW excludes TPEx interim (not cumulative)", !identical(ynow_tpex$period_kind, "cumulative"))
check("YNOW TPEx-only interim sets interim_excluded", isTRUE(ynow_tpex$interim_excluded))
check("YNOW with no annual facts is unknown", identical(ynow_tpex$period_kind, "unknown"))
check("YNOW does not claim tpex_summary when interim unused", !identical(ynow_tpex$source, "tpex_summary"))
check("YNOW TPEx-only unit is full session currency", identical(ynow_tpex$unit, "full"))
en_ynow <- ynow_statement_basis_text(ynow_tpex, "en")
zh_ynow <- ynow_statement_basis_text(ynow_tpex, "zh-TW")
check("YNOW en label does not say Cumulative", !grepl("Cumulative", en_ynow, fixed = TRUE))
check("YNOW en label says Period unknown", grepl("Period unknown", en_ynow, fixed = TRUE))
check("YNOW en label notes interim excluded", grepl("Interim cumulative excluded", en_ynow, fixed = TRUE))
check("YNOW en label shows rendered unit TWD", grepl("Unit TWD", en_ynow, fixed = TRUE))
check("YNOW en label does not claim thousands", !grepl("thousands", en_ynow, fixed = TRUE))
check("YNOW zh-TW label has 期間未知", grepl("期間未知", zh_ynow, fixed = TRUE))
check("YNOW zh-TW label notes 已排除累計期中資料", grepl("已排除累計期中資料", zh_ynow, fixed = TRUE))
check("YNOW zh-TW label shows 單位 TWD", grepl("單位 TWD", zh_ynow, fixed = TRUE))
check("YNOW zh-TW label does not claim 仟元", !grepl("仟元", zh_ynow, fixed = TRUE))
check("YNOW zh-TW label omits 合併或個體未標示", !grepl("合併或個體未標示", zh_ynow, fixed = TRUE))

yahoo_src <- ynow_statement_source(yahoo, "current_cache", "AAPL", "USD")
yahoo_ctx <- list(ticker = "AAPL", financial_currency = "USD", quote_currency = "USD")
y_is <- ynow_fiscal_history_frame(list(yahoo_src), "Income Statement", yahoo_ctx, allow_interim = FALSE)
y_bs <- ynow_fiscal_history_frame(list(yahoo_src), "Balance Sheet", yahoo_ctx, allow_interim = FALSE)
y_cf <- ynow_fiscal_history_frame(list(yahoo_src), "Cash Flow", yahoo_ctx, allow_interim = FALSE)
ynow_yahoo <- ynow_statement_basis(
  "ynow",
  scraped = yahoo,
  ynow_is = y_is,
  ynow_bs = y_bs,
  ynow_cf = y_cf,
  currency = "USD",
  market_mode = "US"
)
check("YNOW Yahoo annual period_kind annual", identical(ynow_yahoo$period_kind, "annual"))
check("YNOW Yahoo annual source yahoo", identical(ynow_yahoo$source, "yahoo"))
check("YNOW Yahoo interim_excluded FALSE", isFALSE(ynow_yahoo$interim_excluded))
check("YNOW Yahoo unit full", identical(ynow_yahoo$unit, "full"))
en_ynow_yahoo <- ynow_statement_basis_text(ynow_yahoo, "en")
check("YNOW Yahoo en label shows rendered unit USD", grepl("Unit USD", en_ynow_yahoo, fixed = TRUE))
check("YNOW Yahoo en label omits unstated consolidation", !grepl("Consolidation unstated", en_ynow_yahoo, fixed = TRUE))

ynow_tw_yahoo <- ynow_statement_basis(
  "ynow",
  scraped = yahoo,
  ynow_is = y_is,
  ynow_bs = y_bs,
  ynow_cf = y_cf,
  currency = "TWD",
  market_mode = "TW"
)
check("YNOW TW Yahoo unit stays full", identical(ynow_tw_yahoo$unit, "full"))
zh_ynow_tw <- ynow_statement_basis_text(ynow_tw_yahoo, "zh-TW")
check("YNOW TW zh label shows 單位 TWD", grepl("單位 TWD", zh_ynow_tw, fixed = TRUE))
check("YNOW TW zh label does not claim 仟元", !grepl("仟元", zh_ynow_tw, fixed = TRUE))

mixed <- yahoo
mixed[["Income Statement"]] <- list(collapsed = tpex_is, expanded = tpex_is)
attr(mixed, "tpex_filled") <- "Income Statement"
mixed_src <- ynow_statement_source(mixed, "current_cache", "7772.TWO", "USD")
mixed_is <- ynow_fiscal_history_frame(list(mixed_src), "Income Statement", yahoo_ctx, allow_interim = FALSE)
mixed_bs <- ynow_fiscal_history_frame(list(mixed_src), "Balance Sheet", yahoo_ctx, allow_interim = FALSE)
mixed_cf <- ynow_fiscal_history_frame(list(mixed_src), "Cash Flow", yahoo_ctx, allow_interim = FALSE)
ynow_mixed <- ynow_statement_basis(
  "ynow",
  scraped = mixed,
  ynow_is = mixed_is,
  ynow_bs = mixed_bs,
  ynow_cf = mixed_cf,
  currency = "USD",
  market_mode = "US"
)
check("YNOW mixed keeps annual when annual columns remain", identical(ynow_mixed$period_kind, "annual"))
check("YNOW mixed sets interim_excluded", isTRUE(ynow_mixed$interim_excluded))
check("YNOW mixed source yahoo", identical(ynow_mixed$source, "yahoo"))
check("YNOW mixed is not cumulative", !identical(ynow_mixed$period_kind, "cumulative"))

tpex_ye_bs <- data.frame(
  Breakdown = c("Total Assets", "Stockholders Equity"),
  `12/31/2025` = c(5000, 2000),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
tpex_ye <- list(
  "Income Statement" = list(collapsed = empty_cf, expanded = empty_cf),
  "Balance Sheet" = list(collapsed = tpex_ye_bs, expanded = tpex_ye_bs),
  "Cash Flow" = list(collapsed = empty_cf, expanded = empty_cf)
)
attr(tpex_ye, "tpex_filled") <- "Balance Sheet"
attr(tpex_ye, "financialCurrency") <- "TWD"
ye_src <- ynow_statement_source(tpex_ye, "current_cache", "7772.TWO", "TWD")
ye_is <- ynow_fiscal_history_frame(list(ye_src), "Income Statement", ctx, allow_interim = FALSE)
ye_bs <- ynow_fiscal_history_frame(list(ye_src), "Balance Sheet", ctx, allow_interim = FALSE)
ye_cf <- ynow_fiscal_history_frame(list(ye_src), "Cash Flow", ctx, allow_interim = FALSE)
ynow_ye <- ynow_statement_basis(
  "ynow",
  scraped = tpex_ye,
  ynow_is = ye_is,
  ynow_bs = ye_bs,
  ynow_cf = ye_cf,
  currency = "TWD",
  market_mode = "TW"
)
check("YNOW keeps TPEx year-end BS stock", isTRUE(.ynow_basis_frame_has_facts(ye_bs)))
check("YNOW year-end TPEx BS does not claim interim excluded", isFALSE(ynow_ye$interim_excluded))
check("YNOW year-end TPEx-only BS source tpex_summary", identical(ynow_ye$source, "tpex_summary"))
check(
  "YNOW year-end TPEx label omits interim excluded",
  !grepl("Interim cumulative excluded", ynow_statement_basis_text(ynow_ye, "en"), fixed = TRUE)
)

yahoo_plus_tpex_bs <- yahoo
yahoo_plus_tpex_bs[["Balance Sheet"]] <- list(collapsed = tpex_ye_bs, expanded = tpex_ye_bs)
attr(yahoo_plus_tpex_bs, "tpex_filled") <- "Balance Sheet"
attr(yahoo_plus_tpex_bs, "financialCurrency") <- "USD"
mix_ye_src <- ynow_statement_source(yahoo_plus_tpex_bs, "current_cache", "AAPL", "USD")
mix_ye_is <- ynow_fiscal_history_frame(list(mix_ye_src), "Income Statement", yahoo_ctx, allow_interim = FALSE)
mix_ye_bs <- ynow_fiscal_history_frame(list(mix_ye_src), "Balance Sheet", yahoo_ctx, allow_interim = FALSE)
mix_ye_cf <- ynow_fiscal_history_frame(list(mix_ye_src), "Cash Flow", yahoo_ctx, allow_interim = FALSE)
ynow_mix_ye <- ynow_statement_basis(
  "ynow",
  scraped = yahoo_plus_tpex_bs,
  ynow_is = mix_ye_is,
  ynow_bs = mix_ye_bs,
  ynow_cf = mix_ye_cf,
  currency = "USD",
  market_mode = "US"
)
check("YNOW Yahoo annual plus TPEx year-end BS source yahoo", identical(ynow_mix_ye$source, "yahoo"))
check("YNOW Yahoo annual plus TPEx year-end BS not interim excluded", isFALSE(ynow_mix_ye$interim_excluded))

fx_fail <- scale_financial_df_money(yahoo_is, "TWD", "USD", usd_twd = NA_real_)
check("failed FX keeps statement currency tag", identical(attr(fx_fail, "money_ccy"), "TWD"))
check(
  "rendered currency follows failed FX tag",
  identical(ynow_basis_rendered_currency(fx_fail, fallback = "USD"), "TWD")
)
fx_ok <- scale_financial_df_money(yahoo_is, "TWD", "USD", usd_twd = 32)
check(
  "rendered currency follows successful FX tag",
  identical(ynow_basis_rendered_currency(fx_ok, fallback = "TWD"), "USD")
)

check("consolidation stays unstated without confirming attr", identical(yahoo_basis$consolidation, "unstated"))
confirmed <- yahoo
attr(confirmed, "consolidation") <- "consolidated"
confirmed_basis <- ynow_statement_basis(
  "company_balance",
  scraped = confirmed,
  collapsed = yahoo_bs,
  currency = "USD",
  market_mode = "US"
)
check("confirming attr can set consolidated", identical(confirmed_basis$consolidation, "consolidated"))
check(
  "confirmed consolidated appears on the label",
  grepl("Consolidated", ynow_statement_basis_text(confirmed_basis, "en"), fixed = TRUE)
)
check(
  "unstated Yahoo label omits Consolidated",
  !grepl("Consolidated", en_yahoo, fixed = TRUE)
)

ui_node <- ynow_statement_basis_ui(yahoo_basis, "en", "ynow_fs_basis_income")
ui_html <- as.character(ui_node)
check("UI helper emits stable income id", grepl('id="ynow_fs_basis_income"', ui_html, fixed = TRUE))

css <- paste(readLines("www/ynow_chrome.css", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "Lite CSS still hides Company FS tabs",
  grepl(
    'body.ynow-lite #dashboard_fin_report.nav-tabs > li:not(:has(> a[data-value="corp_events"]))',
    css,
    fixed = TRUE
  )
)

ui_src <- paste(readLines("ynow_ui.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("Company IS UI mounts basis output", grepl('uiOutput("ynow_fs_basis_income_ui")', ui_src, fixed = TRUE))
check("Company BS UI mounts basis output", grepl('uiOutput("ynow_fs_basis_balance_ui")', ui_src, fixed = TRUE))
check("Company CF UI mounts basis output", grepl('uiOutput("ynow_fs_basis_cashflow_ui")', ui_src, fixed = TRUE))
dec_src <- paste(readLines("investment_decision_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("YNOW masthead mounts basis output", grepl('uiOutput("ynow_fs_basis_ynow_ui")', dec_src, fixed = TRUE))
srv_src <- paste(readLines("ynow_server.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "basis labels wait for scraped statements",
  grepl("req\\(scraped_financials\\(\\)\\)", srv_src) &&
    grepl('output\\$ynow_fs_basis_income_ui <- renderUI\\(\\{\\n    session_currency\\(\\); statement_currency\\(\\); fx_usd_twd\\(\\); ui_locale\\(\\); market_mode\\(\\); req\\(scraped_financials\\(\\)\\)', srv_src)
)
check(
  "basis labels use rendered money currency",
  grepl("ynow_basis_rendered_currency", srv_src, fixed = TRUE)
)
check(
  "Company DT tables no longer repeat the thousands caption",
  !grepl("caption = if \\(!is\\.null\\(prep\\$caption\\)\\)", srv_src)
)

if (fail > 0L) {
  cat("FAILED:", fail, "check(s)\n")
  quit(status = 1L)
}
cat("All statement basis checks passed\n")
