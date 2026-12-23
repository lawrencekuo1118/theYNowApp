# Income/Cashflow: Beta (β) sub-tabs are gone; the Model Dashboard BETA block
# sits under Yahoo industry info. Paths resolve from this script so CI can run
# from the repo root.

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
beta_box_fn <- .slice_between(ui_txt, "\\.ynow_dashboard_beta_box_ui\\s*<-\\s*function", "\\.ynow_income_beta_settings_bar_ui\\s*<-\\s*function")

gs_matches <- gregexpr('tabName = "get_started"', ui_txt, fixed = TRUE)[[1]]
gs_start <- if (length(gs_matches) && gs_matches[1] > 0L) gs_matches[length(gs_matches)] else -1L
gs_end <- if (gs_start > 0L) regexpr('tabName = "snapshot"', substr(ui_txt, gs_start, nchar(ui_txt)), fixed = TRUE)[1] else -1L
gs_chunk <- if (gs_start > 0L && gs_end > 0L) substr(ui_txt, gs_start, gs_start + gs_end - 1L) else ""

yahoo_pos <- regexpr('id = "ynow_industry_info_yahoo"', ui_txt, fixed = TRUE)[1]
bar_call_pos <- regexpr(".ynow_income_beta_settings_bar_ui()", ui_txt, fixed = TRUE)[1]
typeahead_pos <- regexpr("Shared ticker typeahead", ui_txt, fixed = TRUE)[1]

check("DCF shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', dcf_shell))
check("DDM shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', ddm_shell))
check("RI shell has no Beta (β) tabPanel", !grepl('"Beta \\(β\\)"', ri_shell))
check("DCF shell has no dcf_beta_u_apply_source", !grepl("dcf_beta_u_apply_source", dcf_shell, fixed = TRUE))
check("DDM shell has no ddm_beta_u_apply_source", !grepl("ddm_beta_u_apply_source", ddm_shell, fixed = TRUE))
check("RI shell has no ri_beta_u_apply_source", !grepl("ri_beta_u_apply_source", ri_shell, fixed = TRUE))

check("BETA box helper exists", nzchar(beta_box_fn))
check("BETA box keeps beta_u_apply_source", grepl("beta_u_apply_source", ui_txt, fixed = TRUE) && grepl("beta_overview_section_ui()", beta_box_fn, fixed = TRUE))
check("BETA box keeps Peer Unlever", grepl("beta_unlever_section_ui()", beta_box_fn, fixed = TRUE))
check("BETA box keeps Rolling β", grepl("beta_rolling_section_ui()", beta_box_fn, fixed = TRUE))
check("BETA box keeps apply_beta_u_selected via overview", grepl("apply_beta_u_selected", ui_txt, fixed = TRUE))
check("pinned bar helper exists", nzchar(bar_fn))
check("pinned bar hosts the dashboard BETA box", grepl(".ynow_dashboard_beta_box_ui()", bar_fn, fixed = TRUE))
check(
  "pinned bar is gated to DCF / DDM / RI sidebar tabs",
  grepl("input.sidebar_tabs == 'dcf_calculator'", bar_fn, fixed = TRUE) &&
    grepl("input.sidebar_tabs == 'ddm_calculator'", bar_fn, fixed = TRUE) &&
    grepl("input.sidebar_tabs == 'ri_calculator'", bar_fn, fixed = TRUE)
)
bar_condition <- .slice_between(bar_fn, "condition = paste\\(", "\\),")
check(
  "pinned bar is not gated to other top-level tabs",
  !grepl("get_started", bar_condition, fixed = TRUE) &&
    !grepl("smart_analysis", bar_condition, fixed = TRUE) &&
    !grepl("pb_calculator", bar_condition, fixed = TRUE) &&
    !grepl("nav_calculator", bar_condition, fixed = TRUE) &&
    !grepl("sidebar_tabs == 'dashboard'", bar_condition, fixed = TRUE)
)
check("Yahoo industry marker is in dashboard UI", yahoo_pos > 0L)
check("pinned bar is invoked after Yahoo industry info", bar_call_pos > yahoo_pos && yahoo_pos > 0L)
check("pinned bar sits before ticker typeahead script", typeahead_pos > bar_call_pos && bar_call_pos > 0L)
check("Model Dashboard no longer hosts section:beta_box", !grepl("section:beta_box", gs_chunk, fixed = TRUE))
check("Model Dashboard no longer hosts title BETA tabBox", !grepl('title = "BETA"', gs_chunk, fixed = TRUE))
check("BETA block remains on the Income/Cashflow chrome", grepl(".ynow_dashboard_beta_box_ui()", ui_txt, fixed = TRUE))
ddm_body_slice <- .slice_between(ui_txt, "\\.ynow_page_ui_ddm\\s*<-\\s*function", "\\.ynow_dcf_shell_ui\\s*<-\\s*function")
check("DDM D0 shell hosts the discount block", grepl("ynow_ddm_d0_discount_block", ddm_shell, fixed = TRUE))
check("DDM body no longer hosts a standalone DIVIDEND DISCOUNT block", !grepl("DIVIDEND DISCOUNT", ddm_body_slice, fixed = TRUE))

check("server still reads beta_u_apply_source", grepl("input$beta_u_apply_source", srv_txt, fixed = TRUE))
check("server observes apply_beta_u_selected", grepl("input$apply_beta_u_selected", srv_txt, fixed = TRUE))
check("old income beta mirror ids are gone", !grepl("income_beta_u_apply_source|income_apply_beta_u_selected", ui_txt) && !grepl("income_beta_u_apply_source|income_apply_beta_u_selected", srv_txt))
check("wave2 shells no longer require model Beta radios", !grepl("dcf_beta_u_apply_source|ddm_beta_u_apply_source|ri_beta_u_apply_source", wave_txt))

check("en-US BETA box title", grepl('box_beta = "BETA"', loc_txt, fixed = TRUE))
check("zh-TW Beta Overview label", grepl('tab_beta_overview = "Beta 總覽"', loc_txt, fixed = TRUE))
check(
  "zh-TW DDM help points to the BETA block",
  grepl("Yahoo 產業資訊下方的 BETA 區塊", loc_txt, fixed = TRUE)
)

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All income Beta pin checks passed.\n")
