#!/usr/bin/env Rscript
# UI medium defects: Lite FINANCIAL REPORT hide, Book multiples tab, DCF/DDM/WACC locale.
# Run: cd app_28.0/tests && YNOW_DEBUG_SKIP_PY=1 Rscript test_ui_medium_defects.R

Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
root <- if (file.exists("ynow_ui.R")) {
  "."
} else if (file.exists("../ynow_ui.R")) {
  ".."
} else {
  stop("Run from app_28.0 or app_28.0/tests")
}
setwd(root)

fail <- 0L
check <- function(label, cond) {
  ok <- isTRUE(cond)
  cat(if (ok) "PASS" else "FAIL", "-", label, "\n")
  if (!ok) fail <<- fail + 1L
  invisible(ok)
}

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
})

html <- as.character(tabBox(
  title = "FINANCIAL REPORT",
  id = "dashboard_fin_report",
  width = "auto",
  tabPanel("Income Statement", "is"),
  tabPanel(title = "Board / CB", value = "corp_events", "cb")
))
check(
  "tabBox id sits on the nav ul",
  grepl('<ul[^>]*class="[^"]*nav-tabs[^"]*"[^>]*id="dashboard_fin_report"', html) ||
    grepl('<ul[^>]*id="dashboard_fin_report"[^>]*class="[^"]*nav-tabs', html)
)
check(
  "tab-content is a sibling of that ul",
  grepl('id="dashboard_fin_report"', html) &&
    !grepl('id="dashboard_fin_report"[^>]*>\\s*<div class="tab-content"', html) &&
    grepl('</ul>\\s*<div class="tab-content"', html)
)
check(
  "corp_events pane uses data-value, not #shiny-tab-corp_events",
  grepl('data-value="corp_events"', html) &&
    !grepl('id="shiny-tab-corp_events"', html)
)

css <- paste(readLines("www/ynow_chrome.css", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
js <- paste(readLines("www/ynow_app.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "Lite hide targets the ul that carries the id",
  grepl(
    '#dashboard_fin_report.nav-tabs > li:not(:has(> a[data-value="corp_events"]))',
    css,
    fixed = TRUE
  )
)
check(
  "Lite pane rule uses the sibling tab-content and data-value",
  grepl(
    '#dashboard_fin_report.nav-tabs + .tab-content > .tab-pane[data-value="corp_events"]',
    css,
    fixed = TRUE
  )
)
check(
  "no child combinator that misses an id-on-ul tabBox",
  !grepl("#dashboard_fin_report > .nav-tabs", css, fixed = TRUE) &&
    !grepl("#dashboard_fin_report > .tab-content", css, fixed = TRUE) &&
    !grepl("#dashboard_fin_report > .nav-tabs", js, fixed = TRUE)
)
check(
  "Lite active probe reads anchors inside the ul",
  grepl("#dashboard_fin_report li.active a", js, fixed = TRUE)
)

ui <- paste(readLines("ynow_ui.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
mod <- paste(readLines("relative_multiples_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
book_tab <- regmatches(
  ui,
  regexpr('id = "ynow_menu_rel_book"[\\s\\S]{0,220}?tabName = "([^"]+)"', ui, perl = TRUE)
)
book_name <- sub('.*tabName = "([^"]+)".*', "\\1", book_tab)
check("Book multiples uses a dedicated tabName", identical(book_name, "rel_mult_book"))
pb_menu <- gregexpr('menuSubItem\\([\\s\\S]{0,240}?tabName = "pb_calculator"', ui, perl = TRUE)[[1]]
check("Justified P/B is the only menu item on pb_calculator", length(pb_menu[pb_menu > 0]) == 1L)
check(
  "relative module ships a book body and host",
  grepl('tabName = "rel_mult_book"', mod, fixed = TRUE) &&
    grepl("rel_mult_book = tagList(", mod, fixed = TRUE) &&
    grepl("calc_pb_implied_price", mod, fixed = TRUE)
)
source("auth_account.R", local = TRUE)
check(
  "Lite still omits the book multiples tab with the other relative families",
  "rel_mult_book" %in% ynow_sidebar_lite_omit_tabs()
)

source("ui_locale.R", local = FALSE, encoding = "UTF-8")
need_keys <- c(
  "fcf_g_method_insufficient", "fcf_g_method_with_value", "fcf_g_kpi_title",
  "fcf_g_applied", "fcf_g_capped", "fcf_g_ceiling_off",
  "ddm_ke_source_capm", "ddm_ke_source_manual", "ddm_ke_tab_note",
  "ibx_ddm_ke_title", "ibx_re_title", "ibx_rd_title", "wacc_result_line",
  "rel_formula_book", "rel_settings_book_note", "rel_multiples_vbx_pb",
  "param_audit_pdf_page_rel_book"
)
for (k in need_keys) {
  en <- ui_str(k, "en")
  zh <- ui_str(k, "zh-TW")
  check(
    paste("locale key", k),
    !identical(en, k) && !identical(zh, k) && !grepl("[\u4e00-\u9fff]", en, perl = TRUE)
  )
}
check(
  "en growth value template formats a percent",
  grepl("12.50%", sprintf(ui_str("fcf_g_method_with_value", "en"), "12.50"), fixed = TRUE)
)

srv <- paste(readLines("ynow_server.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
fcf <- paste(readLines("fcf_projection_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "growth select label is not forced to Chinese",
  !grepl('updateSelectInput(session, "g_growth_method", label = "預估', srv, fixed = TRUE) &&
    !grepl('label = paste0("預估營收成長率', srv, fixed = TRUE)
)
check(
  "estimated-g infoBox title uses ui_str",
  grepl("output$ibx_estimated_g <- renderInfoBox", srv, fixed = TRUE) &&
    grepl("fcf_g_kpi_title", srv, fixed = TRUE)
)
check(
  "DDM Ke and WACC infoBoxes use locale titles",
  grepl("ibx_ddm_ke_title", srv, fixed = TRUE) &&
    grepl("ibx_re_title", srv, fixed = TRUE) &&
    grepl("ibx_rd_title", srv, fixed = TRUE) &&
    grepl("ddm_ke_source_capm", srv, fixed = TRUE) &&
    grepl("ddm_ke_tab_note", srv, fixed = TRUE)
)
check(
  "FCF growth status line uses ui_str",
  grepl("fcf_g_applied", fcf, fixed = TRUE) &&
    grepl("fcf_g_capped", fcf, fixed = TRUE)
)
check(
  "Calculate WACC result slot is bound",
  grepl("output$wacc_result", srv, fixed = TRUE) &&
    grepl('htmlOutput("wacc_result")', ui, fixed = TRUE)
)
px <- tryCatch(calc_pb_implied_price(10, 1.5), error = function(e) NULL)
if (is.null(px)) {
  source("relative_multiples_module.R", local = TRUE, encoding = "UTF-8")
  px <- tryCatch(calc_pb_implied_price(10, 1.5), error = function(e) NULL)
}
check(
  "P/B implied price is BVPS times the multiple",
  is.list(px) && identical(px$status, "ok") &&
    isTRUE(abs(px$implied_price - 15) < 1e-9)
)
check(
  "nonpositive BVPS does not invent a price",
  is.list(px) && identical(calc_pb_implied_price(-1, 1.5)$status, "unavailable")
)

if (fail > 0L) {
  cat("FAIL", fail, "checks\n")
  quit(status = 1)
}
cat("PASS ui medium defects\n")
