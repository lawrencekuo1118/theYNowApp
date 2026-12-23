# Income/Cashflow: Beta (β) sub-tabs are gone; one pinned bar sits under Yahoo industry info.
# Paths resolve from this script so CI can run from the repo root.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
root <- if (file.exists(file.path(test_dir, "..", "ynow_ui.R"))) {
  normalizePath(file.path(test_dir, ".."))
} else if (file.exists("ynow_ui.R")) {
  normalizePath(".")
} else {
  stop("Cannot locate ynow_ui.R")
}
setwd(root)

fail <- 0L
check <- function(name, ok) {
  if (isTRUE(ok)) {
    cat("PASS ", name, "\n", sep = "")
  } else {
    fail <<- fail + 1L
    cat("FAIL ", name, "\n", sep = "")
  }
}

ui_txt <- paste(readLines("ynow_ui.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ri_txt <- paste(readLines("ri_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
srv_txt <- paste(readLines("ynow_server.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
wave_txt <- paste(readLines("wave2_readiness_shells.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
loc_txt <- paste(readLines("ui_locale.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")

.slice_between <- function(txt, start_pat, end_pat) {
  fn <- regexpr(start_pat, txt, perl = TRUE)[1]
  if (fn < 1L) return("")
  rest <- substr(txt, fn, nchar(txt))
  nxt <- regexpr(end_pat, substring(rest, 2L), perl = TRUE)[1]
  if (nxt < 1L) return(rest)
  substr(rest, 1L, nxt)
}

dcf_shell <- .slice_between(ui_txt, "\\.ynow_dcf_shell_ui\\s*<-\\s*function", "\\.ynow_dcf_body_ui\\s*<-\\s*function")
ddm_shell <- .slice_between(ui_txt, "\\.ynow_ddm_shell_ui\\s*<-\\s*function", "\\.ynow_page_ui_ddm\\s*<-\\s*function")
ri_shell <- .slice_between(ri_txt, "ri_module_shell_ui\\s*<-\\s*function", "ri_module_body_ui\\s*<-\\s*function")
bar_fn <- .slice_between(ui_txt, "\\.ynow_income_beta_settings_bar_ui\\s*<-\\s*function", "beta_overview_section_ui\\s*<-\\s*function")

yahoo_pos <- regexpr('id = "ynow_industry_info_yahoo"', ui_txt, fixed = TRUE)[1]
bar_call_pos <- regexpr(".ynow_income_beta_settings_bar_ui()", ui_txt, fixed = TRUE)[1]
typeahead_pos <- regexpr("Shared ticker typeahead", ui_txt, fixed = TRUE)[1]

check("DCF shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', dcf_shell))
check("DDM shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', ddm_shell))
check("RI shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', ri_shell))
check("DCF shell has no dcf_beta_u_apply_source", !grepl("dcf_beta_u_apply_source", dcf_shell, fixed = TRUE))
check("DDM shell has no ddm_beta_u_apply_source", !grepl("ddm_beta_u_apply_source", ddm_shell, fixed = TRUE))
check("RI shell has no ri_beta_u_apply_source", !grepl("ri_beta_u_apply_source", ri_shell, fixed = TRUE))

check("pinned bar helper exists", nzchar(bar_fn))
check("pinned bar uses income_beta_u_apply_source", grepl("income_beta_u_apply_source", bar_fn, fixed = TRUE))
check("pinned bar uses income_apply_beta_u_selected", grepl("income_apply_beta_u_selected", bar_fn, fixed = TRUE))
check(
  "pinned bar is gated to DCF / DDM / RI sidebar tabs",
  grepl("input.sidebar_tabs == 'dcf_calculator'", bar_fn, fixed = TRUE) &&
    grepl("input.sidebar_tabs == 'ddm_calculator'", bar_fn, fixed = TRUE) &&
    grepl("input.sidebar_tabs == 'ri_calculator'", bar_fn, fixed = TRUE)
)
check(
  "pinned bar is not gated to other top-level tabs",
  !grepl("dashboard", bar_fn, fixed = TRUE) &&
    !grepl("get_started", bar_fn, fixed = TRUE) &&
    !grepl("smart_analysis", bar_fn, fixed = TRUE) &&
    !grepl("pb_calculator", bar_fn, fixed = TRUE) &&
    !grepl("nav_calculator", bar_fn, fixed = TRUE)
)
check("Yahoo industry marker is in dashboard UI", yahoo_pos > 0L)
check("pinned bar is invoked after Yahoo industry info", bar_call_pos > yahoo_pos && yahoo_pos > 0L)
check("pinned bar sits before ticker typeahead script", typeahead_pos > bar_call_pos && bar_call_pos > 0L)

check("server syncs income_beta_u_apply_source", grepl("income_beta_u_apply_source", srv_txt, fixed = TRUE))
check("server observes income_apply_beta_u_selected", grepl("income_apply_beta_u_selected", srv_txt, fixed = TRUE))
check("wave2 shells no longer require model Beta radios", !grepl("dcf_beta_u_apply_source|ddm_beta_u_apply_source|ri_beta_u_apply_source", wave_txt))

check("en-US bar title", grepl('income_beta_bar_title = "Beta settings"', loc_txt, fixed = TRUE))
check("zh-TW bar title", grepl('income_beta_bar_title = "Beta 設定"', loc_txt, fixed = TRUE))
check(
  "zh-TW DDM help points to the pinned bar",
  grepl("Yahoo 產業資訊下方的 Beta 設定列", loc_txt, fixed = TRUE)
)

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All income Beta pin checks passed.\n")
