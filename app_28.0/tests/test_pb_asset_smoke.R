#!/usr/bin/env Rscript
# Offline smoke: Book/Asset P/B hot path (formula + justified targets + module wiring).
# Asserts current outputs — does not change valuation formulas.
# Run: cd app_28.0/tests && YNOW_DEBUG_SKIP_PY=1 Rscript test_pb_asset_smoke.R

local({
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grepl("^--file=", args)])
  cands <- character()
  if (length(f) == 1L && nzchar(f[[1]])) {
    cands <- c(
      cands,
      file.path(dirname(normalizePath(f[[1]], mustWork = FALSE)), "ynow_test_app_dir.R")
    )
  }
  wd <- normalizePath(getwd(), mustWork = FALSE)
  cands <- c(
    cands,
    file.path(wd, "ynow_test_app_dir.R"),
    file.path(wd, "tests", "ynow_test_app_dir.R"),
    file.path(wd, "app_28.0", "tests", "ynow_test_app_dir.R")
  )
  hit <- cands[nzchar(cands) & !is.na(cands) & file.exists(cands)]
  if (!length(hit)) stop("Cannot locate ynow_test_app_dir.R", call. = FALSE)
  source(hit[[1]], local = FALSE)
})
root <- ynow_test_app_dir("setup.R")
setwd(root)
Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")

source("setup.R", local = FALSE)
source("pb_asset_module.R", local = FALSE)

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}
approx_eq <- function(a, b, tol = 1e-8) {
  is.finite(a) && is.finite(b) && abs(a - b) <= tol
}

check("pb_asset_module_server exported", exists("pb_asset_module_server", mode = "function"))
check("pb_asset_module_ui exported", exists("pb_asset_module_ui", mode = "function"))
check(".pb_formula_p exported", exists(".pb_formula_p", mode = "function"))
check("derive_pb_targets exported", exists("derive_pb_targets", mode = "function"))

# Fair Value = basis × target P/B
check("P/B linear BVPS×1.5", approx_eq(.pb_formula_p(12, 1.5), 18))
check("P/B TBVPS path", approx_eq(.pb_formula_p(10, 2.0), 20))
check("P/B NA when basis<=0", !is.finite(.pb_formula_p(0, 1.5)) && !is.finite(.pb_formula_p(-2, 1.5)))
check("P/B NA when pb<=0", !is.finite(.pb_formula_p(12, 0)) && !is.finite(.pb_formula_p(12, -1)))

# Book metric parts → per-share (settings sections)
check(".pb_bvps_from_parts exported", exists(".pb_bvps_from_parts", mode = "function"))
check(".pb_tbvps_from_parts exported", exists(".pb_tbvps_from_parts", mode = "function"))
check(".pb_navps_from_parts exported", exists(".pb_navps_from_parts", mode = "function"))
check("BVPS = equity÷shares", approx_eq(.pb_bvps_from_parts(1200, 100), 12))
check("BVPS NA when shares<=0", !is.finite(.pb_bvps_from_parts(100, 0)))
check(
  "TBVPS deducts goodwill+intangibles",
  approx_eq(.pb_tbvps_from_parts(1200, goodwill = 100, intangibles = 100, shares = 100), 10)
)
check(
  "TBVPS floors at 0",
  approx_eq(.pb_tbvps_from_parts(50, goodwill = 80, intangibles = 0, shares = 10), 0)
)
check(
  "No-MTM holdco path = Adjusted BVPS",
  approx_eq(.pb_navps_from_parts(1000, investments = 200, holdco_discount = 0.20, shares = 100), 9.6) &&
    identical(.pb_nav_metric_kind(0, 0), "adjusted_bvps")
)
check(
  "Adjusted BVPS clamps discount to 50%",
  approx_eq(.pb_adjusted_bvps_from_parts(1000, investments = 200, holdco_discount = 0.90, shares = 100), 9)
)
check(
  "True NAVPS uses Equity+ΔA−ΔL",
  approx_eq(
    .pb_navps_from_parts(
      1000, investments = 200, holdco_discount = 0.20, shares = 100,
      delta_asset = 100, delta_liability = 50, apply_holdco = FALSE
    ),
    10.5
  ) && identical(.pb_nav_metric_kind(100, 50), "navps")
)
check(
  "NAV HoldCo on investments when apply_holdco",
  approx_eq(
    .pb_navps_from_parts(
      1000, investments = 200, holdco_discount = 0.20, shares = 100,
      delta_asset = 100, delta_liability = 50, apply_holdco = TRUE
    ),
    10.1
  )
)
check(
  "Fair Price BVPS×P/B from parts",
  approx_eq(.pb_formula_p(.pb_bvps_from_parts(1200, 100), 1.5), 18)
)
check(
  "Fair Price TBVPS×P/TBV",
  approx_eq(.pb_formula_p(10, 1.2), 12) && identical(.pb_multiple_name("tbvps"), "P/TBV")
)
check(
  "Fair Price NAVPS×P/NAV",
  approx_eq(.pb_formula_p(8, 0.9), 7.2) && identical(.pb_multiple_name("navps"), "P/NAV")
)
rec_bank <- .pb_recommend_basis("fn.Banking", common_equity = 1000, goodwill = 50, intangibles = 0)
check("Recommend banks → TBVPS", identical(rec_bank$basis, "tbvps"))
rec_reit <- .pb_recommend_basis("re.REIT", common_equity = 1000, has_mtm = FALSE)
check("Recommend REIT → NAVPS low conf", identical(rec_reit$basis, "navps") && identical(rec_reit$confidence, "low"))
rec_neg <- .pb_recommend_basis("ind.Machinery", common_equity = -10, goodwill = 0, intangibles = 0)
check("Neg equity disables BVPS", "bvps" %in% rec_neg$disabled)
rec_tang <- .pb_recommend_basis(
  "fn.Banking", common_equity = 100, goodwill = 80, intangibles = 40
)
check("Neg tangible disables TBVPS", "tbvps" %in% rec_tang$disabled)

# Justified P/B = (ROE − g) / (Ke − g) with pct inputs
just_closed <- (0.15 - 0.03) / (0.10 - 0.03)
tgt_j <- derive_pb_targets(
  roe_pct = 15, ke_pct = 10, g_pct = 3,
  include_justified = TRUE, include_industry = FALSE, include_history = FALSE
)
check("justified P/B closed form", approx_eq(tgt_j$justified, just_closed, 1e-8))
check("justified usable mid", is.finite(tgt_j$mid) && approx_eq(tgt_j$mid, just_closed, 1e-6))

# Fair price from justified multiple on BVPS (module Overview path)
fair <- .pb_formula_p(basis = 25, pb = tgt_j$justified)
check("BVPS×justified fair", approx_eq(fair, 25 * just_closed, 1e-8))

tgt_m <- derive_pb_targets(
  roe_pct = 15, ke_pct = 10, g_pct = 3,
  industry_band = list(low = 1.0, mid = 1.4, high = 1.8),
  include_justified = FALSE, include_industry = TRUE, include_history = FALSE
)
check("multiples mode skips justified", !is.finite(tgt_m$justified) && approx_eq(tgt_m$mid, 1.4, 1e-6))

tgt_ke_g <- derive_pb_targets(
  roe_pct = 15, ke_pct = 3, g_pct = 5,
  include_justified = TRUE, include_industry = FALSE, include_history = FALSE
)
check("justified NA when Ke<=g", !is.finite(tgt_ke_g$justified))

tgt_neg_eq <- derive_pb_targets(
  roe_pct = 15, ke_pct = 10, g_pct = 3,
  book_equity = -100,
  include_justified = TRUE, include_industry = FALSE, include_history = FALSE
)
check("neg equity sets pb_blocked", isTRUE(tgt_neg_eq$pb_blocked))
check("neg equity mid is NA", !is.finite(tgt_neg_eq$mid))

src <- paste(readLines("pb_asset_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("module uses .pb_formula_p", grepl(".pb_formula_p(", src, fixed = TRUE))
check("module uses derive_pb_targets", grepl("derive_pb_targets(", src, fixed = TRUE) ||
  grepl("pb_targets_derived", src, fixed = TRUE))
check("module has justified target mode", grepl('"justified"', src, fixed = TRUE))
check("module tab is pb_calculator", grepl('"pb_calculator"', src, fixed = TRUE))

# Overview is a left sub-tab under the Settings shell tabBox (not a body sibling).
shell <- sub(
  "(?s)^.*pb_asset_module_shell_ui\\s*<-\\s*function.*?\\{(.*)\\}\\s*pb_asset_module_body_ui\\s*<-\\s*function.*$",
  "\\1",
  src,
  perl = TRUE
)
body <- sub(
  "(?s)^.*pb_asset_module_body_ui\\s*<-\\s*function.*?\\{(.*)\\}\\s*pb_asset_module_ui\\s*<-\\s*function.*$",
  "\\1",
  src,
  perl = TRUE
)
check(
  "Overview tab lives in shell",
  grepl('"P/B Overview"', shell, fixed = TRUE) &&
    grepl('value = "pb_overview"', shell, fixed = TRUE)
)
check(
  "Settings + Target tabs stay in shell",
  grepl('"P/B Settings"', shell, fixed = TRUE) &&
    grepl('value = "pb_settings"', shell, fixed = TRUE) &&
    grepl('value = "target_pb"', shell, fixed = TRUE)
)
check(
  "Shell uses DDM-style radio for book metric",
  grepl("radioButtons(", shell, fixed = TRUE) &&
    grepl('ns("basis")', shell, fixed = TRUE) &&
    grepl("pb_basis_label", shell, fixed = TRUE) &&
    grepl("ynow-pb-basis-chrome", shell, fixed = TRUE)
)
radio_pos <- regexpr("radioButtons(", shell, fixed = TRUE)[1]
asset_box_pos <- regexpr('title = "P/B & ASSET VALUE"', shell, fixed = TRUE)[1]
settings_pos <- regexpr('value = "pb_settings"', shell, fixed = TRUE)[1]
check(
  "Book-metric radio sits above P/B & ASSET VALUE tabBox",
  radio_pos > 0 && asset_box_pos > radio_pos
)
check(
  "Book-metric radio is outside Settings tabPanel",
  radio_pos > 0 && settings_pos > radio_pos
)
check(
  "Settings shows one module via conditionalPanel",
  grepl("conditionalPanel(", shell, fixed = TRUE) &&
    grepl("== 'bvps'", shell, fixed = TRUE) &&
    grepl("== 'tbvps'", shell, fixed = TRUE) &&
    grepl("== 'navps'", shell, fixed = TRUE)
)
check(
  "Settings has three BVPS/TBVPS/NAVPS modules",
  grepl('data-ynow-pb-section` = "bvps"', shell, fixed = TRUE) &&
    grepl('data-ynow-pb-section` = "tbvps"', shell, fixed = TRUE) &&
    grepl('data-ynow-pb-section` = "navps"', shell, fixed = TRUE)
)
check(
  "Settings wires per-mode component inputs",
  grepl('ns("common_equity")', shell, fixed = TRUE) &&
    grepl('ns("shares")', shell, fixed = TRUE) &&
    grepl('ns("tb_common_equity")', shell, fixed = TRUE) &&
    grepl('ns("tb_shares")', shell, fixed = TRUE) &&
    grepl('ns("nav_common_equity")', shell, fixed = TRUE) &&
    grepl('ns("nav_shares")', shell, fixed = TRUE) &&
    grepl('ns("goodwill")', shell, fixed = TRUE) &&
    grepl('ns("intangibles")', shell, fixed = TRUE) &&
    grepl('ns("investments")', shell, fixed = TRUE) &&
    grepl('ns("holdco_discount")', shell, fixed = TRUE) &&
    grepl('ns("nav_delta_asset")', shell, fixed = TRUE) &&
    grepl('ns("nav_delta_liability")', shell, fixed = TRUE) &&
    grepl('ns("bvps")', shell, fixed = TRUE) &&
    grepl('ns("tbvps")', shell, fixed = TRUE) &&
    grepl('ns("navps")', shell, fixed = TRUE)
)
check(
  "Target tab has per-mode multiples P/B|P/TBV|P/NAV",
  grepl('ns("pb_mid")', shell, fixed = TRUE) &&
    grepl('ns("ptbv_mid")', shell, fixed = TRUE) &&
    grepl('ns("pnav_mid")', shell, fixed = TRUE)
)
check(
  "Module wires .pb_recommend_basis",
  grepl(".pb_recommend_basis(", src, fixed = TRUE)
)
check(
  "Module labels Adjusted BVPS when no MTM",
  grepl("adjusted_bvps", src, fixed = TRUE) &&
    grepl("Adjusted BVPS", src, fixed = TRUE)
)
# Module markup order: BVPS → TBVPS → NAVPS (visibility gated by radio)
bv_pos <- regexpr('data-ynow-pb-section` = "bvps"', shell, fixed = TRUE)[1]
tb_pos <- regexpr('data-ynow-pb-section` = "tbvps"', shell, fixed = TRUE)[1]
nv_pos <- regexpr('data-ynow-pb-section` = "navps"', shell, fixed = TRUE)[1]
check("Radio precedes BVPS module", radio_pos > 0 && bv_pos > radio_pos)
check("BVPS module precedes TBVPS", bv_pos > 0 && tb_pos > bv_pos)
check("TBVPS module precedes NAVPS", tb_pos > 0 && nv_pos > tb_pos)

# Bugbot #804: missing alert + recompute must not cross modes
server_src <- sub(
  "(?s)^.*pb_asset_module_server\\s*<-\\s*function.*?\\{(.*)\\}\\s*$",
  "\\1",
  src,
  perl = TRUE
)
check(
  "Missing alert scopes to selected basis",
  grepl("switch(", server_src, fixed = TRUE) &&
    grepl('list("TBVPS" = input$tbvps)', server_src, fixed = TRUE) &&
    grepl("nav_label", server_src, fixed = TRUE) &&
    grepl('list("BVPS" = input$bvps)', server_src, fixed = TRUE) &&
    !grepl(
      'check_list = list("BVPS" = input$bvps, "TBVPS" = input$tbvps, "NAVPS" = input$navps)',
      server_src,
      fixed = TRUE
    )
)
check(
  "Calc uses active mode multiples",
  grepl(".pb_active_multiples(", server_src, fixed = TRUE) &&
    grepl(".pb_formula_p(", server_src, fixed = TRUE)
)
check(
  "Recompute is mode-scoped (no all-three rewrite)",
  grepl('.pb_recompute_from_parts("bvps")', server_src, fixed = TRUE) &&
    grepl('.pb_recompute_from_parts("tbvps")', server_src, fixed = TRUE) &&
    grepl('.pb_recompute_from_parts("navps")', server_src, fixed = TRUE) &&
    !grepl('.pb_recompute_from_parts()', server_src, fixed = TRUE)
)
check(
  "Overview not a separate body tabBox",
  !grepl('"P/B Overview"', body, fixed = TRUE) &&
    !grepl('valueBoxOutput(ns("vbx_fair")', body, fixed = TRUE)
)
check(
  "Overview precedes Settings in shell",
  regexpr('"P/B Overview"', shell, fixed = TRUE)[1] <
    regexpr('"P/B Settings"', shell, fixed = TRUE)[1]
)

check(".pb_overview_kpis exported", exists(".pb_overview_kpis", mode = "function"))
kpi_bv <- .pb_overview_kpis("bvps")
kpi_tb <- .pb_overview_kpis("tbvps")
kpi_nv <- .pb_overview_kpis("navps", "navps")
kpi_adj <- .pb_overview_kpis("navps", "adjusted_bvps")
check(
  "Book Value KPIs use BVPS only",
  identical(kpi_bv$metric_input, "bvps") &&
    identical(kpi_bv$fair_key, "pb_vbx_fair_bvps") &&
    identical(kpi_bv$metric_key, "pb_bvps_label") &&
    identical(kpi_bv$mkt_key, "pb_vbx_mkt_bvps")
)
check(
  "Tangible Book KPIs use TBVPS only",
  identical(kpi_tb$metric_input, "tbvps") &&
    identical(kpi_tb$fair_key, "pb_vbx_fair_tbvps") &&
    identical(kpi_tb$metric_key, "pb_tbvps_label") &&
    identical(kpi_tb$mkt_key, "pb_vbx_mkt_tbvps")
)
check(
  "NAV KPIs use NAVPS only",
  identical(kpi_nv$metric_input, "navps") &&
    identical(kpi_nv$fair_key, "pb_vbx_fair_navps") &&
    identical(kpi_nv$metric_key, "nav_navps_label") &&
    identical(kpi_nv$mkt_key, "pb_vbx_mkt_navps")
)
check(
  "NAV without MTM uses Adjusted BVPS labels",
  identical(kpi_adj$metric_input, "navps") &&
    identical(kpi_adj$fair_key, "pb_vbx_fair_adj") &&
    identical(kpi_adj$metric_key, "pb_vbx_adj_bvps") &&
    identical(kpi_adj$mkt_key, "pb_vbx_mkt_adj")
)
check(
  "Unknown basis falls back to Book Value KPIs",
  identical(.pb_overview_kpis("other")$metric_input, "bvps")
)

if (!exists("ui_str", mode = "function") || !exists(".UI_STRINGS", inherits = TRUE)) {
  source("ui_locale.R", local = FALSE)
}
.kpi_label_text <- function(spec, locale) {
  paste(
    ui_str(spec$fair_key, locale),
    ui_str(spec$metric_key, locale),
    ui_str(spec$mkt_key, locale),
    sep = " | "
  )
}
.kpi_has <- function(txt, token) grepl(token, txt, fixed = TRUE)
for (loc in c("en", "zh-TW")) {
  bv_txt <- .kpi_label_text(kpi_bv, loc)
  tb_txt <- .kpi_label_text(kpi_tb, loc)
  nv_txt <- .kpi_label_text(kpi_nv, loc)
  adj_txt <- .kpi_label_text(kpi_adj, loc)
  check(
    paste(loc, "Book Value labels show BVPS and hide TBVPS/NAVPS"),
    .kpi_has(bv_txt, "BVPS") && !.kpi_has(bv_txt, "TBVPS") && !.kpi_has(bv_txt, "NAVPS")
  )
  check(
    paste(loc, "Tangible Book labels show TBVPS and hide NAVPS"),
    .kpi_has(tb_txt, "TBVPS") && !.kpi_has(tb_txt, "NAVPS") &&
      !grepl("(^|[^T])BVPS", tb_txt, perl = TRUE)
  )
  check(
    paste(loc, "NAV labels show NAVPS and hide BVPS/TBVPS"),
    .kpi_has(nv_txt, "NAVPS") && !.kpi_has(nv_txt, "BVPS") && !.kpi_has(nv_txt, "TBVPS")
  )
  check(
    paste(loc, "Adjusted BVPS labels stay on the no-MTM NAV path"),
    .kpi_has(adj_txt, "Adjusted BVPS") && !.kpi_has(adj_txt, "TBVPS") && !.kpi_has(adj_txt, "NAVPS")
  )
}
check(
  "Overview KPI row shows one metric box for the selected sub-model",
  grepl('valueBoxOutput(ns("vbx_metric")', shell, fixed = TRUE) &&
    !grepl('valueBoxOutput(ns("vbx_bvps")', shell, fixed = TRUE) &&
    !grepl('valueBoxOutput(ns("vbx_tbvps")', shell, fixed = TRUE) &&
    !grepl('valueBoxOutput(ns("vbx_navps")', shell, fixed = TRUE)
)
check(
  "Overview KPI labels follow the selected sub-model",
  grepl(".pb_overview_kpis(", server_src, fixed = TRUE) &&
    grepl('output$vbx_metric', server_src, fixed = TRUE) &&
    grepl("spec$fair_key", server_src, fixed = TRUE) &&
    grepl("spec$metric_key", server_src, fixed = TRUE) &&
    grepl("spec$mkt_key", server_src, fixed = TRUE) &&
    !grepl("每股帳面淨值 BVPS", server_src, fixed = TRUE) &&
    !grepl("有形每股淨值 TBVPS", server_src, fixed = TRUE)
)

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All P/B asset smoke checks passed.\n")
