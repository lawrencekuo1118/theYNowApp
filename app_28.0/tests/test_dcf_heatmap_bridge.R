#!/usr/bin/env Rscript
# WACC/g heatmap must match Run DCF: other equity claims, then stage-1 / stage-2 WACC.
args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
app <- dirname(dirname(normalizePath(script)))
Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
source(file.path(app, "setup.R"))

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

check("dcf_fcff_path_equity exists", exists("dcf_fcff_path_equity", mode = "function"))
check("dcf_fcff_wacc_seq exists", exists("dcf_fcff_wacc_seq", mode = "function"))

# Server wiring is checked even before the helpers exist, so the first run
# shows the old bridge still in the heatmap.
srv <- paste(readLines(file.path(app, "ynow_server.R"), warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
start <- regexpr(".build_dcf_sensitivity_matrix <- function", srv, fixed = TRUE)[1]
end <- regexpr(".build_ddm_sensitivity_matrix <- function", srv, fixed = TRUE)[1]
matrix_src <- if (start > 0 && end > start) substr(srv, start, end - 1L) else ""
check("heatmap matrix is present", nzchar(matrix_src))
check("heatmap prices FCFF with dcf_fcff_path_equity",
      grepl("dcf_fcff_path_equity(", matrix_src, fixed = TRUE))
check("heatmap builds the two-stage WACC path with dcf_fcff_wacc_seq",
      grepl("dcf_fcff_wacc_seq(", matrix_src, fixed = TRUE))
check("heatmap still shifts that path by the axis delta",
      grepl("scenario_w_seq <- base_wacc_seq + w_delta", matrix_src, fixed = TRUE))
check("heatmap no longer bridges with ev + cash - debt",
      !grepl("equity_val <- ev + latest_cash - total_debt", matrix_src, fixed = TRUE))

if (!exists("dcf_fcff_path_equity", mode = "function") ||
    !exists("dcf_fcff_wacc_seq", mode = "function")) {
  cat("FAILED ", fail, " heatmap bridge checks\n", sep = "")
  quit(status = 1)
}

# Audit case: FCFF 100 for 5 years, WACC 8%, g 3%, cash 40, debt 150,
# other claims 90, 10 shares. Run DCF 160.13; cash−debt only is 169.13.
fcff5 <- rep(100, 5)
eq <- dcf_fcff_path_equity(
  fcff5, 0.08, 0.03, cash = 40, debt = 150, other_claims = 90
)
eq_drop <- dcf_fcff_path_equity(
  fcff5, 0.08, 0.03, cash = 40, debt = 150, other_claims = 0
)
check("other claims cut equity by the claim balance", abs((eq_drop - eq) - 90) < 1e-6)
check("per share matches Run DCF 160.13", abs(eq / 10 - 160.13) < 0.01)
check("dropping claims reprints the old heatmap 169.13", abs(eq_drop / 10 - 169.13) < 0.01)
check("unknown other claims do not publish an equity value",
      !is.finite(dcf_fcff_path_equity(fcff5, 0.08, 0.03, cash = 40, debt = 150, other_claims = NA_real_)))

# Audit case: FCFF lags a 12% then 3% revenue path (FCFF_t = prior revenue).
# n = 6, stage-1 years = 3, WACC 12% then 8%, g = 3%.
# Staged EV 2267.87 vs every year at 8% EV 2518.76, on a 100x scale of the unit path.
prev <- 1
unit <- numeric(6)
g_rev <- c(0.12, 0.12, 0.12, 0.03, 0.03, 0.03)
for (i in seq_len(6)) {
  unit[i] <- prev
  prev <- prev * (1 + g_rev[i])
}
path <- unit * 100
staged_seq <- dcf_fcff_wacc_seq(6, 0.12, 0.08, 3)
check("two-stage sequence is stage-1 then stage-2",
      isTRUE(all.equal(staged_seq, c(rep(0.12, 3), rep(0.08, 3)))))
ev_staged <- dcf_fcff_path_equity(path, staged_seq, 0.03, cash = 0, debt = 0, other_claims = 0)
ev_flat <- dcf_fcff_path_equity(path, rep(0.08, 6), 0.03, cash = 0, debt = 0, other_claims = 0)
check("staged EV matches Run DCF 2267.87", abs(ev_staged - 2267.87) < 0.02)
check("flat stage-2 EV is the old heatmap 2518.76", abs(ev_flat - 2518.76) < 0.02)
check("center cell is not the all-stage-2 discount", abs(ev_staged - ev_flat) > 1)

# Axis shock moves both stages by the same amount. Terminal rate is the axis.
shocked <- staged_seq + 0.01
ev_shock <- dcf_fcff_path_equity(path, shocked, 0.03, cash = 0, debt = 0, other_claims = 0)
tail_only <- c(rep(0.12, 3), rep(0.09, 3))
ev_tail <- dcf_fcff_path_equity(path, tail_only, 0.03, cash = 0, debt = 0, other_claims = 0)
check("a WACC-axis step discounts every year at the shifted rate",
      is.finite(ev_shock) && abs(ev_shock - ev_staged) > 1)
check("shifting only stage-2 is a different value",
      is.finite(ev_tail) && abs(ev_shock - ev_tail) > 1)

bad_yr <- dcf_fcff_wacc_seq(6, 0.12, 0.08, 0)
check("stage length outside (0, n) does not invent a split",
      length(bad_yr) == 6L && all(!is.finite(bad_yr)))

if (fail > 0L) {
  cat("FAILED ", fail, " heatmap bridge checks\n", sep = "")
  quit(status = 1)
}
cat("All DCF heatmap bridge checks passed.\n")
