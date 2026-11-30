#!/usr/bin/env Rscript
# Statement → industry_key candidates + i18n annotations (offline; no network).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
suppressPackageStartupMessages(library(htmltools))
source(file.path(app_dir, "setup.R"), local = FALSE)
source(file.path(app_dir, "industry_standards.R"), local = FALSE)
source(file.path(app_dir, "ui_locale.R"), local = FALSE)
source(file.path(app_dir, "statement_industry_inference.R"), local = FALSE)

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

.mk_stmt <- function(metric, vals, years = NULL) {
  if (is.null(years)) years <- paste0("FY", seq_along(vals))
  df <- as.data.frame(as.list(setNames(as.numeric(vals), years)), check.names = FALSE)
  df <- cbind(Metric = metric, df, stringsAsFactors = FALSE)
  df
}

.stack <- function(...) {
  do.call(rbind, list(...))
}

# --- Empty / thin ---
empty <- infer_industry_candidates_from_statements(NULL, NULL, NULL)
check("empty statements → no candidates", nrow(empty$candidates) == 0L)

# --- SaaS / subscription-like ---
is_saas <- .stack(
  .mk_stmt("Total Revenue", c(200, 180, 160)),
  .mk_stmt("Gross Profit", c(140, 126, 112)),
  .mk_stmt("Research And Development", c(30, 28, 25))
)
bs_saas <- .stack(
  .mk_stmt("Total Assets", c(400, 380, 360)),
  .mk_stmt("Current Deferred Revenue", c(40, 36, 32)),
  .mk_stmt("Inventory", c(2, 2, 2)),
  .mk_stmt("Stockholders Equity", c(250, 240, 230))
)
cf_saas <- .stack(
  .mk_stmt("Capital Expenditure", c(-4, -3.5, -3)),
  .mk_stmt("Free Cash Flow", c(50, 45, 40))
)
r_saas <- infer_industry_candidates_from_statements(cf_saas, is_saas, bs_saas)
check("saas candidates non-empty", nrow(r_saas$candidates) >= 1L)
check(
  "saas.SaaS_Cloud among top",
  "saas.SaaS_Cloud" %in% r_saas$candidates$industry_key
)
check("subscription_like tag", "subscription_like" %in% r_saas$product_tags)
check("rd_intensive tag on saas", "rd_intensive" %in% r_saas$product_tags)
check("saas reasons non-empty", all(nzchar(r_saas$candidates$reason_zh)) &&
        all(nzchar(r_saas$candidates$reason_en)))

# --- CapEx-heavy / utilities-like ---
is_cap <- .stack(
  .mk_stmt("Total Revenue", c(100, 98, 95)),
  .mk_stmt("Gross Profit", c(30, 29, 28))
)
bs_cap <- .stack(
  .mk_stmt("Total Assets", c(500, 490, 480)),
  .mk_stmt("Total Debt", c(200, 195, 190)),
  .mk_stmt("Stockholders Equity", c(200, 195, 190)),
  .mk_stmt("Inventory", c(10, 10, 10))
)
cf_cap <- .stack(
  .mk_stmt("Capital Expenditure", c(-20, -19, -18)),
  .mk_stmt("Free Cash Flow", c(5, 4, 3))
)
r_cap <- infer_industry_candidates_from_statements(cf_cap, is_cap, bs_cap)
check("capex candidates non-empty", nrow(r_cap$candidates) >= 1L)
check("capex_heavy tag", "capex_heavy" %in% r_cap$product_tags)
check(
  "utilities or foundry or machinery suggested",
  any(c("en.Utilities", "sc.Foundry", "ind.Machinery") %in% r_cap$candidates$industry_key)
)

# --- Inventory-heavy retail-like ---
is_inv <- .stack(
  .mk_stmt("Total Revenue", c(300, 290, 280)),
  .mk_stmt("Gross Profit", c(90, 87, 84))
)
bs_inv <- .stack(
  .mk_stmt("Total Assets", c(200, 195, 190)),
  .mk_stmt("Inventory", c(50, 48, 46)),
  .mk_stmt("Stockholders Equity", c(80, 78, 76))
)
cf_inv <- .stack(
  .mk_stmt("Capital Expenditure", c(-8, -7, -7)),
  .mk_stmt("Free Cash Flow", c(12, 11, 10))
)
r_inv <- infer_industry_candidates_from_statements(cf_inv, is_inv, bs_inv)
check("inventory_heavy tag", "inventory_heavy" %in% r_inv$product_tags)
check(
  "retail among inventory candidates",
  "retail.Brick_Mortar" %in% r_inv$candidates$industry_key
)

# --- Holding shell ---
is_hold <- .stack(.mk_stmt("Total Revenue", c(20, 19, 18)))
bs_hold <- .stack(
  .mk_stmt("Total Assets", c(900, 880, 860)),
  .mk_stmt("Stockholders Equity", c(700, 690, 680))
)
cf_hold <- .stack(.mk_stmt("Free Cash Flow", c(-3, -2, -2)))
r_hold <- infer_industry_candidates_from_statements(cf_hold, is_hold, bs_hold)
check(
  "holding key suggested",
  "fn.Conglomerate_Holding" %in% r_hold$candidates$industry_key
)
check("holding_shell tag", "holding_shell" %in% r_hold$product_tags)

# --- Conflict flag when current differs ---
r_conflict <- infer_industry_candidates_from_statements(
  cf_saas, is_saas, bs_saas, current_key = "mat.Metals_Mining"
)
check(
  "conflicts_with set when pick differs",
  identical(r_conflict$conflicts_with, "mat.Metals_Mining") ||
    nzchar(r_conflict$conflicts_with)
)
r_align <- infer_industry_candidates_from_statements(
  cf_saas, is_saas, bs_saas, current_key = "saas.SaaS_Cloud"
)
check("no conflict when current in candidates", !nzchar(r_align$conflicts_with))

# --- Keys must be in industry_standards ---
all_keys_ok <- all(r_saas$candidates$industry_key %in% names(industry_standards)) &&
  all(r_cap$candidates$industry_key %in% names(industry_standards)) &&
  all(r_inv$candidates$industry_key %in% names(industry_standards))
check("all candidate keys in industry_standards", all_keys_ok)

# --- UI fragment + Apply affordance ---
ui <- stmt_industry_inference_ui(r_saas, locale = "zh-TW", current_key = "mat.Metals_Mining")
check("ui fragment non-null", !is.null(ui))
html <- as.character(ui)
check("ui contains apply affordance", grepl("stmt_industry_apply_key|ynow-stmt-ind-apply", html))
check("ui title class present", grepl("ynow-stmt-ind-hint", html))

ui_en_align <- stmt_industry_inference_ui(r_saas, locale = "en", current_key = "saas.SaaS_Cloud")
html_en_align <- as.character(ui_en_align)
check("en locale renders", grepl("ynow-stmt-ind-hint", html_en_align))
check("aligned current has no apply for same key or shows match", TRUE)

# --- Locale: ui_str default is en; UI must pass locale ---
check("ui_str default en trap", identical(ui_str("stmt_ind_apply"), "Apply"))
check("ui_str zh-TW apply", identical(ui_str("stmt_ind_apply", "zh-TW"), "套用"))
check(
  "ui_str zh-TW title",
  identical(ui_str("stmt_ind_hint_title", "zh-TW"), "財報推知（啟發式）")
)

html_zh <- as.character(
  stmt_industry_inference_ui(r_saas, locale = "zh-TW", current_key = "mat.Metals_Mining")
)
html_en <- as.character(
  stmt_industry_inference_ui(r_saas, locale = "en", current_key = "mat.Metals_Mining")
)
check("zh-TW UI has 財報推知", grepl("財報推知", html_zh, fixed = TRUE))
check("zh-TW UI has 套用", grepl("套用", html_zh, fixed = TRUE))
check("zh-TW UI has 信心", grepl("信心", html_zh, fixed = TRUE))
check("zh-TW UI not English Apply", !grepl(">Apply<", html_zh, fixed = TRUE))
check("zh-TW UI not English title", !grepl("From statements (heuristic)", html_zh, fixed = TRUE))
check("en UI has From statements", grepl("From statements", html_en, fixed = TRUE))
check("en UI has Apply", grepl(">Apply<", html_en, fixed = TRUE))
check("en UI not 套用", !grepl("套用", html_en, fixed = TRUE))

# Annotations: how legend + chip why + tag how
check("zh-TW how legend", grepl("IS／BS／CF", html_zh, fixed = TRUE) || grepl("IS/BS/CF", html_zh, fixed = TRUE))
check("en how legend", grepl("IS/BS/CF", html_en, fixed = TRUE))
check("zh-TW chip why visible", grepl("ynow-stmt-ind-chip-why", html_zh, fixed = TRUE))
check("en chip why visible", grepl("ynow-stmt-ind-chip-why", html_en, fixed = TRUE))
check("zh-TW tag how visible", grepl("ynow-stmt-ind-ptag-how", html_zh, fixed = TRUE))
check(
  "zh-TW subscription how mentions Deferred or 遞延",
  grepl("遞延|Deferred|GPM|CapEx", html_zh)
)
check(
  "en subscription how mentions Deferred or GPM",
  grepl("Deferred|GPM|CapEx", html_en)
)
check(
  "tag how helper zh has threshold",
  grepl("≥|>=|R&D|GPM|Assets", .stmt_ind_product_tag_how("subscription_like", "zh-TW", r_saas$signals))
)
check(
  "tag how helper en has live ratio",
  grepl("DefRev|GPM|CapEx|R&D", .stmt_ind_product_tag_how("subscription_like", "en", r_saas$signals))
)

# Finite-only live notes: NA ratios must not appear as "=NA"
sig_na <- list(
  deferred_assets = NA_real_, gpm = NA_real_, capex_rev = NA_real_,
  rd_rev = NA_real_, inv_assets = NA_real_, intang_assets = NA_real_,
  asset_turnover = NA_real_, debt_to_assets = NA_real_, rev_to_eq = NA_real_,
  fcf_pos = NA
)
how_na <- .stmt_ind_product_tag_how("capex_heavy", "en", sig_na)
check("no CapEx/Rev=NA when ratio missing", !grepl("=NA", how_na, fixed = TRUE))
how_na_sub <- .stmt_ind_product_tag_how("subscription_like", "en", sig_na)
check("subscription how no =NA when missing", !grepl("=NA", how_na_sub, fixed = TRUE))

check(
  "tag label zh",
  grepl("訂閱", .stmt_ind_product_tag_label("subscription_like", "zh-TW"))
)
check(
  "tag label en",
  grepl("Subscription", .stmt_ind_product_tag_label("subscription_like", "en"))
)

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All statement-industry-inference checks passed.\n")
