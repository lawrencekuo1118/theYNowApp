# RI Ke settings tab: rendered HTML matches the DDM Ke layout markers.

suppressPackageStartupMessages({
  if (!requireNamespace("shiny", quietly = TRUE)) stop("shiny required")
  if (!requireNamespace("shinydashboard", quietly = TRUE)) stop("shinydashboard required")
  if (!requireNamespace("htmltools", quietly = TRUE)) stop("htmltools required")
  library(shiny)
  library(shinydashboard)
  if (requireNamespace("magrittr", quietly = TRUE)) library(magrittr)
})
if (!exists("%>%", mode = "function")) {
  `%>%` <- function(lhs, rhs) {
    call <- substitute(rhs)
    call[[length(call) + 1L]] <- lhs
    eval(call, envir = parent.frame())
  }
}

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
root <- if (file.exists(file.path(test_dir, "..", "ri_module.R"))) {
  normalizePath(file.path(test_dir, ".."))
} else if (file.exists("ri_module.R")) {
  "."
} else if (file.exists("../ri_module.R")) {
  ".."
} else {
  stop("Cannot locate ri_module.R")
}
setwd(root)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

if (!exists("ui_i18n", mode = "function")) {
  ui_i18n <- function(key, fallback = NULL) {
    shiny::tags$span(`data-i18n` = key, fallback %||% key)
  }
}

icon <- function(...) shiny::tags$i(class = "fa")
withSpinner <- function(x, ...) x
plotlyOutput <- function(...) shiny::tags$div(class = "plotly-stub")
if (!requireNamespace("DT", quietly = TRUE)) stop("DT required")

ynow_calc_btn <- function(input_id, label, block = TRUE) {
  shiny::actionButton(input_id, label, class = "ynow-btn-calc")
}
ynow_reset_defaults_btn <- function(input_id, label = "Reset", block = TRUE) {
  shiny::actionButton(input_id, label, class = "ynow-btn-reset")
}
ynow_calc_reset_row <- function(calc_ui, reset_ui, sync_ui = NULL) {
  shiny::tagList(calc_ui, reset_ui, sync_ui)
}
.ynow_beta_above_sensitivity_slot_ui <- function(tab) {
  shiny::tags$div(id = paste0("ynow_beta_slot_", tab))
}
.ddm_two_stage_params_box <- function() shiny::tags$div(id = "ddm-two-stage-stub")
.ddm_formula_banner <- function() shiny::tags$div(id = "ddm-formula-stub")
rd_estimate_settings_ui <- function(...) shiny::tags$div()
ddm_ke_bridge_settings_ui <- function(...) shiny::tags$div()

APP_DEFAULTS <- list(
  ri_roe = 15, ri_years = 5, ddm_ke = 8, sgr = 2, ri_payout = 40,
  roe_method = "constant",
  ddm_mode = "gordon", ddm_d0 = 1, ddm_g = 2, ddm_sync_central_g = TRUE,
  use_est_re = TRUE,
  capm_rf = 4, capm_rm = 8, capm_beta = 1, sync_gs_beta = TRUE
)

source("ui_locale.R", local = FALSE, encoding = "UTF-8")
source("ri_module.R", local = FALSE, encoding = "UTF-8")

.extract_fn <- function(path, name) {
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  pat <- paste0("(?s)", name, "\\s*<-\\s*function\\b")
  m <- regexpr(pat, txt, perl = TRUE)
  if (m[1] < 1L) stop("missing function ", name)
  start <- as.integer(m[1])
  rest <- substring(txt, start, nchar(txt))
  depth <- 0L
  end <- NA_integer_
  chars <- strsplit(rest, "", fixed = TRUE)[[1]]
  in_str <- FALSE
  quote <- ""
  esc <- FALSE
  for (i in seq_along(chars)) {
    ch <- chars[[i]]
    if (in_str) {
      if (esc) {
        esc <- FALSE
      } else if (ch == "\\") {
        esc <- TRUE
      } else if (ch == quote) {
        in_str <- FALSE
      }
      next
    }
    if (ch == "'" || ch == "\"") {
      in_str <- TRUE
      quote <- ch
      next
    }
    if (ch == "{") depth <- depth + 1L
    if (ch == "}") {
      depth <- depth - 1L
      if (depth == 0L) {
        end <- i
        break
      }
    }
  }
  if (is.na(end)) stop("unbalanced function ", name)
  eval(parse(text = substring(rest, 1L, end)), envir = globalenv())
}

.extract_fn("ynow_ui.R", "capm_beta_settings_ui")
.extract_fn("ynow_ui.R", ".ynow_ddm_shell_ui")

html_of <- function(ui) paste(as.character(ui), collapse = "\n")

tab_anchors <- function(html) {
  m <- gregexpr("<a\\b[^>]*data-value=\"[^\"]+\"[^>]*>", html, perl = TRUE)
  tags <- regmatches(html, m)[[1]]
  if (!length(tags)) return(character())
  gsub("^.*data-value=\"([^\"]+)\".*$", "\\1", tags)
}

fail <- 0L
check <- function(name, ok) {
  if (isTRUE(ok)) {
    cat("PASS ", name, "\n", sep = "")
  } else {
    fail <<- fail + 1L
    cat("FAIL ", name, "\n", sep = "")
  }
}

ri_shell <- html_of(ri_module_shell_ui("mod_ri"))
ri_tabs <- tab_anchors(ri_shell)
cat("RI shell tabs: ", paste(ri_tabs, collapse = " | "), "\n", sep = "")

check("RI Ke tab exists", "Ke" %in% ri_tabs)
check(
  "RI Overview before RI Settings and Ke",
  {
    ov <- match("ri_overview", ri_tabs)
    !is.na(ov) && ov < match("RI Settings", ri_tabs) &&
      match("RI Settings", ri_tabs) < match("Ke", ri_tabs)
  }
)
check("mod_ri-ri_ke is present", grepl("mod_ri-ri_ke", ri_shell, fixed = TRUE))
check("Ke Estimate marker exists", grepl("Ke Estimate", ri_shell, fixed = TRUE) || grepl("ynow_ri_ke_box_title", ri_shell, fixed = TRUE))
check("Ke formula banner exists", grepl("ynow_ri_ke_formula_banner", ri_shell, fixed = TRUE))
check("CAPM Estimate Ke marker exists", grepl("CAPM Estimate Ke", ri_shell, fixed = TRUE) || grepl("ynow_ri_capm_box_title", ri_shell, fixed = TRUE))
check("Use estimated Ke marker exists", grepl("ri_use_estimated_re", ri_shell, fixed = TRUE) && grepl("ynow_ri_use_estimated_ke_label", ri_shell, fixed = TRUE))
check("RI CAPM mirror ids exist", grepl("ri_capm_rf", ri_shell, fixed = TRUE) && grepl("ri_sync_gs_beta", ri_shell, fixed = TRUE))
check("Calculate Ke button exists", grepl("calc_ri_ke", ri_shell, fixed = TRUE))
check("Estimate Ke CAPM button exists", grepl("calc_ri_capm", ri_shell, fixed = TRUE))

# Years/g row on RI Settings should not host the Ke numeric.
settings_chunk <- ri_shell
years_pos <- regexpr("mod_ri-ri_years", settings_chunk, fixed = TRUE)[1]
g_pos <- regexpr("mod_ri-ri_g", settings_chunk, fixed = TRUE)[1]
ke_pos <- regexpr("mod_ri-ri_ke", settings_chunk, fixed = TRUE)[1]
check(
  "RI Settings years/g row is not the only Ke field host",
  years_pos > 0L && g_pos > 0L && ke_pos > 0L && ke_pos > g_pos
)

ddm_shell <- html_of(.ynow_ddm_shell_ui())
check("DDM Ke tab still exists", "Ke" %in% tab_anchors(ddm_shell))
check("DDM Ke numeric still present", grepl("mod_ddm-ke", ddm_shell, fixed = TRUE))
check("DDM Use estimated Ke still present", grepl("ddm_use_estimated_re", ddm_shell, fixed = TRUE))
check("DDM Calculate Ke still present", grepl("calc_ddm_ke", ddm_shell, fixed = TRUE))
check("DDM Ke formula banner still present", grepl("ynow_ddm_ke_formula_banner", ddm_shell, fixed = TRUE))

en_note <- ui_str("ri_ke_tab_note", "en")
zh_note <- ui_str("ri_ke_tab_note", "zh-TW")
check("ri_ke_tab_note en is RI copy", grepl("^RI:", en_note) && grepl("DDM", en_note, fixed = TRUE))
check("ri_ke_tab_note zh-TW is RI copy", grepl("RI：", zh_note, fixed = TRUE) && grepl("DDM", zh_note, fixed = TRUE))
check("RI bridge title names RI", identical(ui_str("ri_ke_bridge_title", "en"), "Ke and RI"))
check("RI bridge zh title names RI", grepl("RI", ui_str("ri_ke_bridge_title", "zh-TW"), fixed = TRUE))
server_txt <- paste(readLines("ynow_server.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check(
  "RI Ke observer ignores delayed CAPM echoes",
  grepl("ri_ke_push_hist", server_txt, fixed = TRUE) &&
    grepl("ri_use_estimated_re", server_txt, fixed = TRUE)
)
check(
  "stale CAPM echo restores the current followed RI Ke",
  grepl("updateNumericInput(session, \"mod_ri-ri_ke\", value = round(estimated, 2))", server_txt, fixed = TRUE)
)
check(
  "RI reset restores Use estimated Ke",
  grepl("mod_ri-btn_reset_ri_params", server_txt, fixed = TRUE) &&
    grepl("ri_use_estimated_re", server_txt, fixed = TRUE)
)
check("RI followed WACC override source en", identical(ui_str("ri_ke_source_wacc", "en"), "Source: manual / rₑ override"))
check("RI followed WACC override source zh-TW", grepl("rₑ", ui_str("ri_ke_source_wacc", "zh-TW"), fixed = TRUE))

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All RI Ke settings tab checks passed.\n")
