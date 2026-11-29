#!/usr/bin/env Rscript
# Canonical valuation-formula checks (no network).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
source(file.path(app_dir, "setup.R"), local = FALSE)
source(file.path(app_dir, "market_profile.R"), local = FALSE)
source(file.path(app_dir, "ri_module.R"), local = FALSE)
source(file.path(app_dir, "nav_module.R"), local = FALSE)
source(file.path(app_dir, "backtest_module.R"), local = FALSE)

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

# Gordon DDM: V0 = D1/(r−g), D1 = D0(1+g). StockFeel example: D0=1, g=5%, r=10% → 21
p_ddm <- .ddm_formula_p0(d0 = 1, g = 0.05, r = 0.10)
check("DDM Gordon V0 = D1/(r-g)", approx_eq(p_ddm, 1.05 / 0.05))
check("DDM Gordon StockFeel example", approx_eq(p_ddm, 21))
check("DDM Gordon ke alias equals r", approx_eq(.ddm_formula_p0(d0 = 1, g = 0.05, ke = 0.10), p_ddm))

# SPM (Brown & Abraham): V0 = E·g/r² + D/r
p_spm <- .ddm_formula_spm(eps = 2, d = 1, g = 0.05, r = 0.10)
check("DDM SPM closed form", approx_eq(p_spm, 2 * 0.05 / 0.01 + 1 / 0.10))

# When ROE = r and g = ROE × retention, SPM = forward-D Gordon D/(r−g)
eps0 <- 2; d_fwd <- 1; r0 <- 0.10; b <- 1 - d_fwd / eps0; g_eq <- r0 * b
p_spm_eq <- .ddm_formula_spm(eps = eps0, d = d_fwd, g = g_eq, r = r0)
p_ggm_fwd <- d_fwd / (r0 - g_eq)
check("DDM SPM equals forward Gordon when ROE=r", approx_eq(p_spm_eq, p_ggm_fwd, 1e-10))
check("DDM SPM equals E/r when ROE=r", approx_eq(p_spm_eq, eps0 / r0, 1e-10))

# SPM allows r <= g mathematically (no r−g denominator)
check("DDM SPM finite when r < g", is.finite(.ddm_formula_spm(eps = 2, d = 1, g = 0.12, r = 0.10)))
check("DDM SPM NA when r <= 0", !is.finite(.ddm_formula_spm(eps = 2, d = 1, g = 0.05, r = 0)))

# Two-stage DDM with g1 = g2 equals Gordon for any n
p_ts_eq <- .ddm_formula_two_stage(d0 = 1, g1 = 0.05, n = 5, g2 = 0.05, r = 0.10)
check("DDM two-stage g1=g2 equals Gordon", approx_eq(p_ts_eq, p_ddm, 1e-10))

# Two-stage: V0 = Σ Dt/(1+r)^t + Pn/(1+r)^n ; Pn = Dn(1+g2)/(r−g2)
d0 <- 1; g1 <- 0.08; n1 <- 2L; g2 <- 0.04; r <- 0.10
d1 <- d0 * (1 + g1)
d2 <- d0 * (1 + g1)^2
pn <- d2 * (1 + g2) / (r - g2)
p_ts_closed <- d1 / (1 + r) + (d2 + pn) / (1 + r)^2
p_ts <- .ddm_formula_two_stage(d0 = d0, g1 = g1, n = n1, g2 = g2, r = r)
check("DDM two-stage n=2 closed form", approx_eq(p_ts, p_ts_closed, 1e-10))

# P/B: P = BVPS × target
check("P/B linear", approx_eq(.pb_formula_p(basis = 12, pb = 1.5), 18))

# Pure NAV: P = NAVPS × multiple
check("NAV linear", approx_eq(.nav_formula_p(navps = 20, multiple = 0.9), 18))

# derive_pb_targets without Justified (multiples mode)
tgt_m <- derive_pb_targets(
  roe_pct = 15, ke_pct = 10, g_pct = 3,
  industry_band = list(low = 1.0, mid = 1.4, high = 1.8),
  include_justified = FALSE, include_industry = TRUE, include_history = FALSE
)
check("multiples mode skips justified", !is.finite(tgt_m$justified) && approx_eq(tgt_m$mid, 1.4, 1e-6))

# FCFE conversion: FCFE = FCFF − Int(1−T) + g×debt (debt then compounds)
fcfe_path <- fcff_to_fcfe(c(100, 110), interest_after_tax = 10, debt0 = 200, g_path = 0.05)
check("FCFE y1", approx_eq(fcfe_path[1], 100 - 10 + 0.05 * 200))
check("FCFE y2", approx_eq(fcfe_path[2], 110 - 10 * 210 / 200 + 0.05 * 210))
comp <- fcff_to_fcfe_components(c(100, 110), interest_after_tax = 10, debt0 = 200, g_path = 0.05)
check("FCFE components match path", approx_eq(comp$FCFE[1], fcfe_path[1]) && approx_eq(comp$FCFE[2], fcfe_path[2]))
# Year-0 after-tax interest must follow beginning debt. Coupon = 10/200.
check("FCFE y2 interest tracks rolled debt", {
  approx_eq(comp$InterestAfterTax[2], 10 * 210 / 200) &&
    approx_eq(comp$FCFE[2], 110 - 10 * 210 / 200 + 0.05 * 210)
})
check("dcf_cf_tag fcff", identical(dcf_cf_tag("fcff"), "FCFF") && identical(dcf_disc_tag("fcff"), "WACC"))
check("dcf_cf_tag fcfe", identical(dcf_cf_tag("fcfe"), "FCFE") && identical(dcf_disc_tag("fcfe"), "Ke"))
check("dcf_yearly_pv_label", {
  grepl("WACC", dcf_yearly_pv_label("fcff"), fixed = TRUE) &&
    grepl("Ke", dcf_yearly_pv_label("fcfe"), fixed = TRUE)
})
check("extract_dcf_claim_series fcff", {
  df <- data.frame(FCFF = c(100, 110))
  all(extract_dcf_claim_series(df, "fcff") == c(100, 110))
})
check("extract_dcf_claim_series fcfe", {
  df <- data.frame(FCFF = c(100, 110))
  approx_eq(extract_dcf_claim_series(df, "fcfe", 10, 200, 0.05)[1], fcfe_path[1])
})

# Holding NAV = Equity − discount × investments
df_nav <- data.frame(
  Metric = c("Common Stock Equity", "Long Term Investments", "Cash And Cash Equivalents"),
  `12/31/2024` = c(1000, 400, 50),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
nav_disc <- extract_nav_components(df_nav, holdco_discount = 0.20)
check("NAV discounted", approx_eq(nav_disc$nav, 1000 - 0.20 * 400))
nav_zero <- extract_nav_components(df_nav, holdco_discount = 0)
check("NAV discount=0 equals equity", approx_eq(nav_zero$nav, 1000))
df_book <- data.frame(
  Metric = "Common Stock Equity",
  `12/31/2024` = 800,
  check.names = FALSE,
  stringsAsFactors = FALSE
)
nav_book <- extract_nav_components(df_book, holdco_discount = 0.20)
check("NAV no investments equals equity", approx_eq(nav_book$nav, 800))
nav_clamp <- extract_nav_components(df_nav, holdco_discount = 0.90)
check("NAV discount clamped to 50%", approx_eq(nav_clamp$discount, 0.5) && approx_eq(nav_clamp$nav, 1000 - 0.5 * 400))

# Signal labels: P vs FV, no inverted jargon
check("signal cheap P<FV", identical(valuation_signal_label(10, 8), VALUATION_SIGNAL_CHEAP))
check("signal expensive P>FV", identical(valuation_signal_label(8, 10), VALUATION_SIGNAL_EXPENSIVE))
check("signal fair", identical(valuation_signal_label(10, 10), VALUATION_SIGNAL_FAIR))

# Live DCF Gordon n=1: EV = F1/(1+r) + F1(1+g)/((r−g)(1+r))
r <- 0.10; g <- 0.03; f0 <- 1
ev <- .dcf_formula_ev(n = 1, r1 = r, g_term = g, g_near = 0, f0 = f0)
ev_closed <- f0 / (1 + r) * (1 + (1 + g) / (r - g))
check("DCF Gordon n=1", approx_eq(ev, ev_closed, 1e-10))

# Unit FCFF path uses NOPAT+D&A−CapEx − ΔRev×NWC (not NI)
fcff1 <- .dcf_unit_fcff_path(
  n = 1, g_near = 0.10, nopat_m = 0.20, depre_m = 0.05, capex_m = 0.08, nwc_m = 0.10
)
rev1 <- 1.10
fcff1_closed <- rev1 * (0.20 + 0.05 - 0.08) - (rev1 - 1) * 0.10
check("FCFF NOPAT path y1", approx_eq(fcff1[1], fcff1_closed))

# Discounting the NOPAT path matches .dcf_formula_ev_from_fcff
ev_path <- .dcf_formula_ev_from_fcff(fcff1, r1 = 0.10, g_term = 0.03)
tv <- fcff1[1] * 1.03 / (0.10 - 0.03)
ev_path_closed <- fcff1[1] / 1.10 + tv / 1.10
check("DCF from NOPAT FCFF", approx_eq(ev_path, ev_path_closed, 1e-10))

# Overview chart: yearly PV must stay below undiscounted CF and must not include TV
cf_chart <- c(100, 110, 121, 133.1, 146.41)
r_chart <- 0.10
pv_chart <- dcf_yearly_cf_pv(cf_chart, r_chart)
check("yearly PV y1 = CF/(1+r)", approx_eq(pv_chart[1], cf_chart[1] / 1.10))
check("yearly PV y5 = CF/(1+r)^5", approx_eq(pv_chart[5], cf_chart[5] / 1.10^5))
check("yearly PV sits below forecast", all(pv_chart < cf_chart))
tv_chart <- dcf_gordon_tv_pv(cf_chart[5], 0.03, r_chart, 1.10^5)
tv_closed <- cf_chart[5] * 1.03 / (0.10 - 0.03)
check("PV(TV) separate from yearly", approx_eq(tv_chart$tv, tv_closed) &&
        approx_eq(tv_chart$pv_tv, tv_closed / 1.10^5))
check("year-5 PV is not CF5+PV(TV)", abs(pv_chart[5] - (pv_chart[5] + tv_chart$pv_tv)) > 1)
pv_ts <- dcf_yearly_cf_pv(c(100, 110), c(0.12, 0.08))
check("two-stage yearly PV", approx_eq(pv_ts[1], 100 / 1.12) &&
        approx_eq(pv_ts[2], 110 / (1.12 * 1.08)))
check("TV blocked when r<=g", !is.finite(dcf_gordon_tv_pv(100, 0.10, 0.10, 1.1)$pv_tv))

# RI: V0 = B0 + PV(RI) + PV(TV)
cell <- compute_ri_valuation(
  b0 = 10, ke = 0.10, g = 0.03, n = 1, payout = 0.40, roe_path = 0.15
)
ri1 <- (0.15 - 0.10) * 10
pv_ri <- ri1 / 1.10
tv_ri <- ri1 * 1.03 / (0.10 - 0.03)
v_closed <- 10 + pv_ri + tv_ri / 1.10
check("RI intrinsic", identical(cell$status, "success") && approx_eq(cell$intrinsic, v_closed, 1e-10))

# PIT hist DCF is geometric FCF0×(1+g)^t, not revenue table
fv <- estimate_hist_dcf(
  fcf0 = 100, cash = 0, debt = 0, shares = 10,
  wacc = 0.10, sgr = 0.03, n_years = 1, g_explicit = 0.05
)
fcf1 <- 100 * 1.05
ev_hist <- fcf1 / 1.10 + (fcf1 * 1.03 / (0.10 - 0.03)) / 1.10
check("PIT DCF geometric", approx_eq(fv, ev_hist / 10, 1e-8))

# PIT FCFE: discount at Ke, no EV→equity cash−debt bridge
fv_fcfe <- estimate_hist_dcf(
  fcf0 = 100, cash = 999, debt = 50, shares = 10,
  wacc = 0.08, sgr = 0.03, n_years = 1, g_explicit = 0.05,
  claim = "fcfe", ke = 0.10, rd = 0.05, tax = 0.21
)
fcf1 <- 100 * 1.05
iat <- 50 * 0.05 * (1 - 0.21)
nb <- 0.05 * 50
fcfe1 <- fcf1 - iat + nb
ev_fcfe <- fcfe1 / 1.10 + (fcfe1 * 1.03 / (0.10 - 0.03)) / 1.10
check("PIT FCFE no cash-debt bridge", approx_eq(fv_fcfe, ev_fcfe / 10, 1e-8))
check("PIT FCFE ignores cash add-back", !approx_eq(fv_fcfe, (ev_fcfe + 999 - 50) / 10, 1e-6))

mk_bs_de <- function(debt, equity) {
  data.frame(
    Item = c("Total Debt", "Common Stock Equity"),
    Y1 = c(debt[1], equity[1]),
    Y2 = c(debt[2], equity[2]),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}
r_neg <- recommend_dcf_claim(mk_bs_de(c(20, 22), c(80, 78)), fcff = 10, fcfe = -2)
check("claim suggest FCFF when FCFE negative", identical(r_neg$prefer, "fcff") && !isTRUE(r_neg$fcfe_ok))
r_hi <- recommend_dcf_claim(mk_bs_de(c(70, 68), c(30, 32)), fcff = 10, fcfe = 4)
check("claim suggest FCFF when high leverage", identical(r_hi$prefer, "fcff") && !isTRUE(r_hi$fcfe_ok))
r_swing <- recommend_dcf_claim(mk_bs_de(c(10, 55), c(90, 45)), fcff = 10, fcfe = 5)
check("claim suggest FCFF when leverage swings", identical(r_swing$prefer, "fcff") && !isTRUE(r_swing$fcfe_ok))
r_ok <- recommend_dcf_claim(mk_bs_de(c(25, 27), c(75, 73)), fcff = 10, fcfe = 6)
check("claim FCFE ok when leverage stable", isTRUE(r_ok$fcfe_ok) && identical(r_ok$prefer, "fcff"))

# CFO identity: FCFF = CFO + Interest×(1−T) − |CapEx|  (Yahoo FCF = 60 is levered)
d_cf_fcff <- data.frame(
  Metric = c("Operating Cash Flow", "Capital Expenditure", "Free Cash Flow"),
  `2024` = c(100, -40, 60),
  `2023` = c(90, -30, 60),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
d_is_fcff <- data.frame(
  Metric = c("Interest Expense", "Net Income Common Stockholders", "Total Revenue", "Pretax Income", "Income Tax Expense"),
  `2024` = c(10, 50, 200, 63.29, 13.29),
  `2023` = c(8, 40, 180, 50, 10.5),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
rec_h <- reconstruct_hist_fcff(d_cf_fcff, d_is = d_is_fcff, tax = 0.21)
check("hist FCFF unlevered vs Yahoo FCF", approx_eq(rec_h$fcff[1], 100 + 10 * 0.79 - 40, 1e-8))
check("hist FCFF exceeds Yahoo FCF by IAT", approx_eq(rec_h$fcff[1] - rec_h$yahoo_fcf[1], 10 * 0.79, 1e-8))

# Market statutory T fallback when IS has no tax lines (TW 20% / US 21%)
d_cf_taxfb <- data.frame(
  Metric = c("Operating Cash Flow", "Capital Expenditure", "Free Cash Flow"),
  `2024` = c(100, -40, 60),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
d_is_notax <- data.frame(
  Metric = "Interest Expense",
  `2024` = 10,
  check.names = FALSE,
  stringsAsFactors = FALSE
)
if (exists("set_market_mode", mode = "function") && exists("statutory_tax_ratio", mode = "function")) {
  set_market_mode("TW")
  check("statutory_tax TW 20%", approx_eq(statutory_tax_ratio("TW"), 0.20))
  rec_tw <- reconstruct_hist_fcff(d_cf_taxfb, d_is = d_is_notax)
  check("hist FCFF TW statutory fallback", approx_eq(rec_tw$tax, 0.20) &&
          approx_eq(rec_tw$fcff[1], 100 + 10 * 0.80 - 40, 1e-8))
  set_market_mode("US")
  check("statutory_tax US 21%", approx_eq(statutory_tax_ratio("US"), 0.21))
  rec_us <- reconstruct_hist_fcff(d_cf_taxfb, d_is = d_is_notax)
  check("hist FCFF US statutory fallback", approx_eq(rec_us$tax, 0.21) &&
          approx_eq(rec_us$fcff[1], 100 + 10 * 0.79 - 40, 1e-8))
}
check("EV to equity bridge", approx_eq(dcf_ev_to_equity(1000, cash = 80, debt = 300), 780))
check("Gordon TV blocked when g>=WACC", !is.finite(dcf_gordon_tv(100, 0.10, 0.10)))
check("Gordon TV blocked when last FCFF negative", !is.finite(dcf_gordon_tv(-50, 0.03, 0.10)))
check("Gordon TV finite when g<WACC and CF>0", approx_eq(dcf_gordon_tv(100, 0.03, 0.10), 100 * 1.03 / 0.07))

d_bs_ri <- data.frame(
  Metric = "Common Stock Equity",
  `2024` = 400,
  `2023` = 350,
  check.names = FALSE,
  stringsAsFactors = FALSE
)
d_cf_neg <- data.frame(
  Metric = c("Operating Cash Flow", "Capital Expenditure", "Free Cash Flow"),
  `2024` = c(80, -200, -120),
  `2023` = c(70, -180, -110),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
d_is_neg <- data.frame(
  Metric = c("Net Income Common Stockholders", "Total Revenue", "Interest Expense", "Pretax Income", "Income Tax Expense"),
  `2024` = c(50, 130, 5, 60, 12),
  `2023` = c(40, 100, 4, 50, 10),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
rec_ri <- recommend_valuation_models(d_cf_neg, d_is = d_is_neg, d_bs = d_bs_ri)
check("NI>0 FCFF<0 recommends RI", identical(rec_ri$primary, "ri"))
check("NI>0 FCFF<0 keeps DCF secondary", identical(rec_ri$secondary, "dcf"))

# Near-term g: formula EV grows year 1 from the trailing base, same as the priced FCFF path.
priced_fcff <- .dcf_unit_fcff_path(
  n = 5, g_near = 0.10, nopat_m = 1, depre_m = 0, capex_m = 0, nwc_m = 0
)
ev_priced <- .dcf_formula_ev_from_fcff(priced_fcff, r1 = 0.09, g_term = 0.03)
ev_formula <- .dcf_formula_ev(n = 5, r1 = 0.09, g_term = 0.03, g_near = 0.10, f0 = 1)
check(
  "formula EV matches priced year-1 growth",
  approx_eq(priced_fcff[1], 1.10) && approx_eq(ev_formula, ev_priced, 1e-8)
)
y2 <- if (exists("dcf_explicit_yr_stage2", mode = "function")) dcf_explicit_yr_stage2(10, 5) else NA_integer_
path_2s <- .dcf_unit_fcff_path(
  n = 10, g_near = 0.12, g_stage2 = 0.03, yr_stage1 = 5, yr_stage2 = 5,
  nopat_m = 1, depre_m = 0, capex_m = 0, nwc_m = 0, two_stage = TRUE
)
ev_2s_path <- .dcf_formula_ev_from_fcff(
  path_2s, r1 = 0.10, g_term = 0.03, r2 = 0.08, yr_stage1 = 5, yr_stage2 = 5
)
ev_2s <- .dcf_formula_ev(
  n = 10, r1 = 0.10, r2 = 0.08, g_term = 0.03, g_near = 0.12,
  yr_stage1 = 5, yr_stage2 = y2, g_stage2 = 0.03, f0 = 1
)
check(
  "two-stage formula EV uses explicit stage-2 years and priced growth",
  is.finite(y2) && y2 == 5L && is.finite(ev_2s) && approx_eq(ev_2s, ev_2s_path, 1e-8)
)
srv <- paste(readLines(file.path(app_dir, "ynow_server.R"), warn = FALSE), collapse = "\n")
hit <- regexpr("output$dcf_param_sensitivity_table", srv, fixed = TRUE)
sens <- if (hit > 0L) substr(srv, hit, hit + 8000L) else ""
check(
  "elasticity table passes yr_stage2",
  grepl("dcf_explicit_yr_stage2", sens, fixed = TRUE) &&
    grepl("yr_stage2", sens, fixed = TRUE)
)
check("blank stage-1 years is invalid without if(NA)", {
  exists("dcf_yr_stage1_invalid", mode = "function") &&
    isTRUE(dcf_yr_stage1_invalid(clamp_yr_stage1(10, NA_real_, 3), 10)) &&
    isTRUE(dcf_yr_stage1_invalid(clamp_yr_stage1(10, 0, 3), 10)) &&
    isTRUE(dcf_yr_stage1_invalid(clamp_yr_stage1(10, 10, 3), 10)) &&
    !isTRUE(dcf_yr_stage1_invalid(clamp_yr_stage1(10, 3, 3), 10))
})
check("Run DCF stops on the stage-1 invalid gate", {
  grepl("dcf_yr_stage1_invalid", srv, fixed = TRUE) &&
    grepl("notif_yr1_invalid", srv, fixed = TRUE)
})

if (fail > 0L) {
  cat(fail, " formula check(s) failed.\n", sep = "")
  quit(status = 1L)
}
cat("All valuation formula checks passed.\n")
