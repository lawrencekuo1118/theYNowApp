# Contract: KPI by Sheet / Crossover KPIs centered; values >> labels; mobile header 1:1:1
# Run: cd app_28.0 && Rscript tests/test_box_value_center_css.R
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
app_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  normalizePath(file.path(dirname(file_arg), ".."), mustWork = TRUE)
} else {
  normalizePath("..", mustWork = TRUE)
}
if (!exists("ynow_test_ui_sources", mode = "function")) {
  source(file.path(app_dir, "tests", "ynow_test_sources.R"), local = FALSE)
}
ui <- ynow_test_ui_sources(app_dir)$shipped
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) cat("OK ", label, "\n", sep = "") else {
    fail <<- fail + 1L
    cat("FAIL ", label, "\n", sep = "")
  }
}
# Only KPI grids are H/V-centered
check("kpi-grid center comment", grepl("KPI by Sheet / Crossover KPIs only", ui, fixed = TRUE))
check("kpi-grid inner flex center", grepl(".ynow-kpi-grid .small-box .inner", ui, fixed = TRUE) &&
        grepl("justify-content: center !important", ui, fixed = TRUE) &&
        grepl("align-items: center !important", ui, fixed = TRUE))
check("kpi-grid value >> label", grepl("clamp(18px, 3.4vw, 28px)", ui, fixed = TRUE) &&
        grepl("clamp(9px, 1.2vw, 11px)", ui, fixed = TRUE))
# Global boxes: no forced center on .inner
check("global small-box inner not text-align center", {
  m <- regexpr("Global boxes:[^\n]*\n\\s*\\.content-wrapper \\.small-box \\.inner \\{[^}]+\\}", ui, perl = TRUE)
  block <- if (m[1] > 0) regmatches(ui, m) else ""
  grepl("padding-right: 44px", block, fixed = TRUE) && !grepl("text-align: center", block, fixed = TRUE)
})
check("global value >> label clamps", grepl("clamp(18px, 2.6vw + 0.45rem, 36px)", ui, fixed = TRUE) &&
        grepl("clamp(10px, 1.1vw, 12px)", ui, fixed = TRUE))
# Mobile header KPI 1:1:1
check("header kpi cols col-xs-4", grepl('class = "ynow-header-kpi-row"', ui, fixed = TRUE) &&
        length(gregexpr('class = "col-xs-4"', ui, fixed = TRUE)[[1]]) >= 3L)
check("header kpi mobile 1:1:1", grepl("LAST PRICE / MARKET CAP / EPS (TTM) 同列 1:1:1", ui, fixed = TRUE) &&
        grepl('ynow-header-kpi-row > [class*="col-"]', ui, fixed = TRUE) &&
        grepl("33.333%", ui, fixed = TRUE))
check("mobile full-width excludes header kpi row", grepl("row:not(.ynow-header-kpi-row)", ui, fixed = TRUE))
# Same content column as Company Overview (.tab-pane --ynow-page-max)
check("header kpi shell matches page max", {
  grepl('class = "ynow-header-kpi-shell"', ui, fixed = TRUE) &&
    grepl(".content-wrapper .ynow-header-kpi-shell", ui, fixed = TRUE) &&
    grepl("max-width: var(--ynow-page-max, 1200px)", ui, fixed = TRUE) &&
    grepl(".ynow-header-kpi-shell > .ynow-header-kpi-row", ui, fixed = TRUE) &&
    grepl("margin-left: 0", ui, fixed = TRUE)
})
# Focus KPI alert bell: inner top-right of vine frame
check("kpi-grid alertable bell inset", grepl(".ynow-kpi-grid .ynow-alertable .ynow-alert-bell", ui, fixed = TRUE) &&
        grepl("z-index: 5", ui, fixed = TRUE))
check("kpi-grid alertable col safety", grepl(".ynow-kpi-grid .ynow-alertable > [class*='col-']", ui, fixed = TRUE))
check("focus vine frame", grepl("@keyframes ynow-focus-vine-breathe", ui, fixed = TRUE) &&
        grepl("ynow-vine-kpi-frame.png", ui, fixed = TRUE) &&
        grepl("border-image-source:", ui, fixed = TRUE) &&
        grepl("animation: ynow-focus-vine-breathe", ui, fixed = TRUE))
# Vine focus stacking must keep AdminLTE icon absolute so V-center holds.
check("focus vine stacking leaves icon out of flex", {
  grepl(".small-box.ynow-focus-metric-box > .inner", ui, fixed = TRUE) &&
    !grepl(".small-box.ynow-focus-metric-box > *", ui, fixed = TRUE)
})
# Value-alert marks: colorless translucent on light cards (no ready/hover blue tint)
check("alert bell colorless translucent", {
  grepl("color: rgba(0, 0, 0, 0.35)", ui, fixed = TRUE) &&
    !grepl("ynow-alertable--ready .ynow-alert-bell {\n          color: rgba(12, 84, 132", ui, fixed = TRUE) &&
    grepl(
      ".ynow-alertable--ready .ynow-alert-bell,\n        .ynow-alertable--ready:hover .ynow-alert-bell,\n        .ynow-alertable--blocked .ynow-alert-bell",
      ui,
      fixed = TRUE
    )
})
# Macro dark KPI ink: light translucent bells (black-on-#0b1220 was invisible)
check("macro alert bell light on dark KPI", {
  grepl(".ynow-macro-kpi-row .ynow-alert-bell", ui, fixed = TRUE) &&
    grepl("rgba(255, 255, 255, 0.55)", ui, fixed = TRUE) &&
    grepl(".ynow-alertable:has(> .ynow-macro-kpi) .ynow-alert-bell", ui, fixed = TRUE)
})
# Model Dashboard valueBox / infoBox: bell above AdminLTE icon chrome
check("valueBox alert bell z-index above box", {
  grepl(".ynow-alertable:has(> .small-box) .ynow-alert-bell", ui, fixed = TRUE) &&
    grepl(".ynow-alertable:has(> .info-box) .ynow-alert-bell", ui, fixed = TRUE)
})
if (fail > 0L) quit(status = 1L)
cat("ALL PASS\n")
