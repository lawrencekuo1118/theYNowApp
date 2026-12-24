#!/usr/bin/env Rscript
# DDM Ke follows the selected Beta CAPM result unless Ke was entered manually.
# Run: cd app_28.0/tests && YNOW_DEBUG_SKIP_PY=1 Rscript test_ddm_ke_from_beta.R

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

check(".ddm_ke_choice_pct exported", exists(".ddm_ke_choice_pct", mode = "function"))

# Rf=5, Rm=8.5, selected β=1.07 → 5 + 1.07*(8.5-5) = 8.745
ke_summary <- .ddm_ke_choice_pct(TRUE, 5, 1.07, 8.5, manual_ke_pct = 9)
check("estimated Ke uses selected Summary β", approx_eq(ke_summary, 8.745))

# Industry β=1.15 → 5 + 1.15*3.5 = 9.025
ke_industry <- .ddm_ke_choice_pct(TRUE, 5, 1.15, 8.5, manual_ke_pct = 8.745)
check("estimated Ke follows a new selected β", approx_eq(ke_industry, 9.025))
check("changing selected β changes estimated Ke", !approx_eq(ke_summary, ke_industry))

ke_manual <- .ddm_ke_choice_pct(FALSE, 5, 1.15, 8.5, manual_ke_pct = 11.11)
check("manual Ke stays as typed", approx_eq(ke_manual, 11.11))
check("manual Ke ignores selected β", !approx_eq(ke_manual, ke_industry))

ke_fallback <- .ddm_ke_choice_pct(TRUE, 5, NA_real_, 8.5, fallback_beta = 1.25)
check("missing selected β falls back to CAPM β", approx_eq(ke_fallback, 9.375))

srv <- paste(readLines("ynow_server.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("DDM module Ke uses ddm_ke_pct", grepl("ddm_ke = reactive\\(\\{[\\s\\S]*?ddm_ke_pct\\(\\)", srv, perl = TRUE))
check("ddm_ke_pct uses .ddm_ke_choice_pct", grepl("ddm_ke_pct <- reactive\\(\\{[\\s\\S]*?\\.ddm_ke_choice_pct", srv, perl = TRUE))
check("server reads selected Beta for DDM Ke", grepl(".compute_selected_beta_u()", srv, fixed = TRUE) &&
  grepl(".ddm_selected_beta_value", srv, fixed = TRUE))
check("CAPM recalc accepts beta_override", grepl("beta_override", srv, fixed = TRUE))
check("selected Beta apply passes beta_override", grepl(".auto_recalc_capm_wacc\\([^)]*beta_override", srv, perl = TRUE))
check("manual DDM Ke is not overwritten by wacc_re", grepl("use_estimated_re", srv, fixed = TRUE) &&
  grepl("mod_ddm-ke", srv, fixed = TRUE))
check("typed Ke uses a tolerance below the 0.01 input step", grepl(".ddm_ke_same", srv, fixed = TRUE) &&
  !grepl("abs(ke - derived) <= 0.02", srv, fixed = TRUE))
check("new ticker clears manual DDM Ke", grepl(".reset_ddm_ke_manual_for_ticker", srv, fixed = TRUE) &&
  grepl("observeEvent(current_ticker()", srv, fixed = TRUE) &&
  grepl("ddm_ke_await_estimate", srv, fixed = TRUE))
fire_at <- regexpr(".ynow_fire_ticker_search <- function", srv, fixed = TRUE)[1]
search_at <- regexpr("observeEvent(input$search", srv, fixed = TRUE)[1]
fire_src <- if (fire_at > 0 && search_at > fire_at) substring(srv, fire_at, search_at - 1L) else ""
check("Search clears manual DDM Ke when the ticker changes",
  grepl(".reset_ddm_ke_manual_for_ticker", fire_src, fixed = TRUE) &&
    grepl("ddm_ke_bound_ticker", fire_src, fixed = TRUE))
check("stale Ke echo is gated by a pending flag", grepl("ddm_ke_echo_pending", srv, fixed = TRUE))
check("manual Ke requires a user edit gesture", grepl("ddm_ke_user_gesture", srv, fixed = TRUE) &&
  grepl("ddm_ke_gesture_wait", srv, fixed = TRUE))
check("new ticker forces the Ke input back to the estimate", grepl("ynow_ddm_ke_apply", srv, fixed = TRUE))
check("manual Ke unchecks estimated Ke in the page", grepl("estimated = FALSE", srv, fixed = TRUE))
check("retyping the previous estimate does not clear the edit gesture",
  grepl("if (is.finite(stored) && .ddm_ke_same(ke, stored)) return()", srv, fixed = TRUE))
check("manual Ke apply does not echo the typed value back",
  grepl("list(estimated = FALSE)", srv, fixed = TRUE) &&
    !grepl("list(ke = round(ke, 2), estimated = FALSE)", srv, fixed = TRUE))
check("estimate refresh does not overwrite an in-progress Ke edit",
  grepl("!.ddm_ke_same(cur, last)", srv, fixed = TRUE))

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All DDM Ke-from-Beta checks passed.\n")
