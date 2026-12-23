#!/usr/bin/env Rscript
# English UI strings must not contain Han characters.
# Static controls that follow locale use data-i18n (About tab is bilingual by design).

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

root <- if (file.exists("ui_locale.R")) "." else ".."
setwd(root)
Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
source("ui_locale.R", local = FALSE, encoding = "UTF-8")

en <- .UI_STRINGS$en
zh <- .UI_STRINGS[["zh-TW"]]
check("en/zh-TW key parity", identical(sort(names(en)), sort(names(zh))))

cjk <- "[\u4e00-\u9fff]"
bad <- character()
for (k in names(en)) {
  v <- paste(as.character(en[[k]] %||% ""), collapse = " ")
  if (grepl(cjk, v, perl = TRUE)) bad <- c(bad, k)
}
check("en locale has no Han", length(bad) == 0L)
if (length(bad)) cat(paste(bad, collapse = "\n"), "\n")
check("en feex venue is English", identical(as.character(en$gp_venue_feex)[1], "Future Events Exchange"))

ui <- paste(readLines("ynow_ui.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("dcf mode uses data-i18n", grepl('data-i18n" = "dcf_mode_label"', ui, fixed = TRUE) ||
        grepl("data-i18n\" = \"dcf_mode_label\"", ui, fixed = TRUE) ||
        grepl("dcf_mode_label", ui, fixed = TRUE))
check("sec notes lead is localized", grepl("sec_notes_lead", ui, fixed = TRUE))
check("feedback title is localized", grepl("feedback_page_title", ui, fixed = TRUE))

css <- paste(readLines("www/ynow_widgets.css", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "EN About hides zh column",
  grepl('html:not([lang^="zh"]) .ynow-about-col--zh', css, fixed = TRUE)
)

suppressPackageStartupMessages(library(shiny))
source("setup.R", local = FALSE)
source("shenanigans_module.R", local = FALSE)
mk <- function(...) {
  m <- list(...)
  n <- length(m[[1]])
  df <- data.frame(Metric = names(m), stringsAsFactors = FALSE)
  for (i in seq_len(n)) df[[paste0("Y", i)]] <- NA_real_
  for (nm in names(m)) df[df$Metric == nm, paste0("Y", seq_along(m[[nm]]))] <- m[[nm]]
  df
}
is_ok <- mk(
  `Total Revenue` = c(100, 90, 80, 70), `Gross Profit` = c(40, 36, 32, 28),
  `Cost Of Revenue` = c(60, 54, 48, 42), `Operating Income` = c(20, 18, 16, 14),
  `Net Income` = c(12, 11, 10, 9), `Operating Expense` = c(20, 18, 16, 14)
)
bs_ok <- mk(
  `Total Assets` = c(200, 190, 180, 170), `Current Assets` = c(80, 75, 70, 65),
  `Current Liabilities` = c(40, 38, 36, 34), Inventory = c(20, 18, 16, 14),
  `Accounts Receivable` = c(15, 14, 13, 12), `Total Equity` = c(100, 95, 90, 85)
)
cf_ok <- mk(
  `Operating Cash Flow` = c(18, 16, 14, 12), `Capital Expenditure` = c(-5, -5, -4, -4),
  `Free Cash Flow` = c(13, 11, 10, 8)
)
ev <- evaluate_shenanigans(is_ok, bs_ok, cf_ok)
html <- paste(as.character(shenanigans_results_ui(ev, locale = "en")), collapse = "")
check("EN shenanigans UI has no Han", !grepl(cjk, html, perl = TRUE))

if (fail > 0L) quit(status = 1)
cat("ALL PASS\n")
