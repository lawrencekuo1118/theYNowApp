# ==========================================
# backtest_validation.R -- The YNow App V12.0
# --------------------------------------------------------------
# Pure (non-Shiny) diagnostic and validation helpers for the
# v12 backtest engine.
#
# Exports:
#   analyze_bh_gap(equity_df, valuation_df)
#   compute_alpha_dashboard(equity_df, rf_annual = 0.04)
#   validate_mos_effectiveness(valuation_df, price_df)
#   validate_fair_value_edge(valuation_df, price_df)
#   summarize_fv_market_validation(valuation_df, from, to, as_of, oos_mode)
#   build_fv_convergence_pairs(valuation_df)  # alias retained
#   summarize_fv_convergence(...)            # alias → summarize_fv_market_validation
#   classify_hfv_scenario(...) / build_hfv_scenario_pairs(...) / summarize_hfv_scenarios(...)
#   build_hfv_direction_forecasts(...) / tip_hfv_direction_forecast(...)
#   pit_param_inventory_table()
# ==========================================

# ---------- small helpers (local, avoid clashing with module) ----------

.bv_safe_num <- function(x, default = NA_real_) {
  x <- suppressWarnings(as.numeric(x)[1])
  if (length(x) < 1 || is.na(x) || !is.finite(x)) default else x
}

.bv_terminal_return <- function(eq) {
  eq <- as.numeric(eq)
  eq <- eq[is.finite(eq)]
  if (length(eq) < 2) return(NA_real_)
  eq[length(eq)] / eq[1] - 1
}

.bv_daily_returns <- function(eq) {
  eq <- as.numeric(eq)
  r <- diff(eq) / head(eq, -1)
  r[!is.finite(r)] <- 0
  r
}

# ==========================================
# 1) Buy-and-Hold attribution
# ==========================================

#' Decompose Strategy A vs Buy&Hold using up-day additive (1−Exp_A)×r.
#'
#' On B&H up-days only, `cash_gap = (1 - Exp_A) * r` is partitioned into:
#' - overvaluation_reduction: signal 偏貴（P>FV） or MOS < 0
#' - early_exit: Exp_A stepped down vs prior 20-session peak (and not overval)
#' - cash_drag: remaining up-day underinvestment (includes structural max_exp<1
#'   and untagged zeros)
#' These three sum to the additive up-day drag. They are **not** a log-wealth
#' identity. Residual (missed_trend) = compounded terminal shortfall − that sum.
#'
#' @param max_exp Strategy max exposure from this run (shown on the panel)
analyze_bh_gap <- function(equity_df, valuation_df, max_exp = 0.90, locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    tryCatch(normalize_ui_locale(locale), error = function(e) "zh-TW")
  } else {
    as.character(locale %||% "zh-TW")[1]
  }
  en <- identical(loc, "en")
  stopifnot(is.data.frame(equity_df))
  if (!("Model_B" %in% colnames(equity_df)) && ("Trade_B" %in% colnames(equity_df))) {
    equity_df$Model_B <- equity_df$Trade_B
  }
  req <- c("Date", "Model_B", "BuyHold", "Exp_A", "Exp_B")
  missing <- setdiff(req, colnames(equity_df))
  if (length(missing) > 0) stop("equity_df missing columns: ", paste(missing, collapse = ", "))
  if (!("Trade_A" %in% colnames(equity_df))) stop("equity_df missing Trade_A")
  eq_a <- equity_df$Trade_A
  eq_b <- if ("Trade_B" %in% colnames(equity_df)) equity_df$Trade_B else equity_df$Model_B

  max_exp <- .bv_safe_num(max_exp, 0.90)
  max_exp <- max(0.5, min(1, max_exp))
  max_exp_pct <- as.integer(round(100 * max_exp))

  bh_term <- .bv_terminal_return(equity_df$BuyHold)
  a_term  <- .bv_terminal_return(eq_a)
  b_term  <- .bv_terminal_return(eq_b)
  shortfall_a <- .bv_safe_num(bh_term, 0) - .bv_safe_num(a_term, 0)
  shortfall_b <- .bv_safe_num(bh_term, 0) - .bv_safe_num(b_term, 0)

  n <- nrow(equity_df)
  bh_ret <- .bv_daily_returns(equity_df$BuyHold)
  exp_a <- equity_df$Exp_A[-1]
  exp_b <- equity_df$Exp_B[-1]

  roll_max_prev <- rep(0, n - 1)
  win <- 20L
  for (k in seq_len(n - 1)) {
    lo <- max(1L, k - win + 1L)
    hi <- k
    if (hi >= lo) {
      roll_max_prev[k] <- max(equity_df$Exp_A[lo:hi], na.rm = TRUE)
      if (!is.finite(roll_max_prev[k])) roll_max_prev[k] <- 0
    }
  }
  early_exit_flag <- (exp_a < (roll_max_prev - 0.05))

  state <- data.frame(
    Date = equity_df$Date,
    signal = NA_character_,
    mos = NA_real_,
    filter_pass = NA,
    stringsAsFactors = FALSE
  )
  n_rebal <- 0L
  n_filter_fail <- 0L
  if (!is.null(valuation_df) && is.data.frame(valuation_df) && nrow(valuation_df) > 0) {
    vd <- valuation_df[order(valuation_df$Date), , drop = FALSE]
    n_rebal <- nrow(vd)
    if ("filter_pass" %in% names(vd)) {
      n_filter_fail <- as.integer(sum(vd$filter_pass %in% FALSE, na.rm = TRUE))
    }
    j <- 1L
    cur_sig <- NA_character_; cur_mos <- NA_real_; cur_fp <- NA
    for (i in seq_len(nrow(state))) {
      while (j <= nrow(vd) && vd$Date[j] <= state$Date[i]) {
        cur_sig <- vd$signal[j]
        cur_mos <- vd$mos[j]
        cur_fp <- if ("filter_pass" %in% names(vd)) isTRUE(vd$filter_pass[j]) else NA
        j <- j + 1L
      }
      state$signal[i] <- cur_sig
      state$mos[i]    <- cur_mos
      state$filter_pass[i] <- cur_fp
    }
  }
  sig <- state$signal[-1]
  mos <- state$mos[-1]
  fp  <- state$filter_pass[-1]

  up <- bh_ret > 0
  cash_gap <- (1 - exp_a) * bh_ret * up

  overval_mask <- up & (
    (!is.na(sig) & sig == "偏貴（P>FV）") | (!is.na(mos) & mos < 0)
  )
  overval_contrib <- sum(cash_gap[overval_mask], na.rm = TRUE)

  early_mask <- up & early_exit_flag & !overval_mask
  early_contrib <- sum(cash_gap[early_mask], na.rm = TRUE)

  rest_mask <- up & !overval_mask & !early_mask
  cash_drag_contrib <- sum(cash_gap[rest_mask], na.rm = TRUE)

  sent_gap <- pmax(exp_a - exp_b, 0) * bh_ret * up
  sent_contrib <- sum(sent_gap, na.rm = TRUE)
  sent_boost <- pmax(exp_b - exp_a, 0) * bh_ret * up
  sent_boost_contrib <- sum(sent_boost, na.rm = TRUE)

  additive_up <- overval_contrib + early_contrib + cash_drag_contrib
  missed_trend <- shortfall_a - additive_up

  frac <- function(x) {
    if (!is.finite(shortfall_a) || abs(shortfall_a) <= 1e-6) return(NA_real_)
    x / shortfall_a
  }

  avg_exp_a <- mean(exp_a, na.rm = TRUE)
  avg_exp_b <- mean(exp_b, na.rm = TRUE)
  cash_share_a <- 1 - .bv_safe_num(avg_exp_a, 0)
  n_ret <- length(exp_a)
  n_up <- sum(up, na.rm = TRUE)
  n_zero_a <- sum(exp_a <= 1e-9, na.rm = TRUE)
  pct_zero_a <- if (n_ret > 0) n_zero_a / n_ret else NA_real_
  n_days_filter_fail <- sum(isFALSE(fp), na.rm = TRUE)
  pct_days_filter_fail <- if (n_ret > 0) n_days_filter_fail / n_ret else NA_real_
  pct_rebal_fail <- if (n_rebal > 0) n_filter_fail / n_rebal else NA_real_

  pct0 <- function(x) sprintf("%.0f%%", 100 * .bv_safe_num(x, 0))

  if (shortfall_a > 0.001) {
    headline <- if (en) "Fundamental strategy NAV lagged Buy & Hold" else "基本面策略淨值落後 Buy & Hold"
    outcome <- "behind"
  } else if (shortfall_a < -0.001) {
    headline <- if (en) "Fundamental strategy NAV led Buy & Hold" else "基本面策略淨值領先 Buy & Hold"
    outcome <- "ahead"
  } else {
    headline <- if (en) "Fundamental strategy NAV was roughly flat vs Buy & Hold" else "基本面策略淨值與 Buy & Hold 大致持平"
    outcome <- "flat"
  }

  bullets <- character(0)
  bullets <- c(bullets, sprintf(
    if (en) {
      "Ending wealth (from 1): fundamental strategy %+0.1f%%, B&H %+0.1f%%, gap %+0.1f pp (compounded). Sentiment strategy %+0.1f%% (vs B&H %+0.1f pp)."
    } else {
      "終值（從 1 起算）：基本面策略 %+0.1f%%，B&H %+0.1f%%，差額 %+0.1f pp（複利）。情緒策略 %+0.1f%%（vs B&H %+0.1f pp）。"
    },
    100 * .bv_safe_num(a_term, 0), 100 * .bv_safe_num(bh_term, 0),
    100 * shortfall_a,
    100 * .bv_safe_num(b_term, 0), 100 * shortfall_b
  ))

  pos_bits <- sprintf(
    if (en) {
      "This run max exposure %d%%; average Exp_A %s (cash-sleeve return = 0). Flat days %d / %d (%s)."
    } else {
      "本次設定最大持股 %d%%；平均 Exp_A %s（現金部位報酬＝0）。空手日 %d／%d（%s）。"
    },
    max_exp_pct, pct0(avg_exp_a), n_zero_a, n_ret, pct0(pct_zero_a)
  )
  if (is.finite(n_rebal) && n_rebal > 0 && is.finite(n_filter_fail) && n_filter_fail > 0) {
    pos_bits <- paste0(
      pos_bits,
      sprintf(
        if (en) {
          " Filter failed: %d / %d rebalances (%s), covering %d days (%s) with Exp_A = 0."
        } else {
          " 持倉條件未過：%d／%d 次再平衡（%s），對應 %d 日（%s）Exp_A＝0。"
        },
        n_filter_fail, n_rebal, pct0(pct_rebal_fail),
        n_days_filter_fail, pct0(pct_days_filter_fail)
      )
    )
  } else if (is.finite(n_rebal) && n_rebal > 0) {
    pos_bits <- paste0(
      pos_bits,
      sprintf(
        if (en) " Filter: all %d rebalances passed (this page does not show Filter flats)." else " 持倉條件：%d 次再平衡皆通過（本頁未顯示 Filter 空手）。",
        n_rebal
      )
    )
  }
  bullets <- c(bullets, pos_bits)

  bullets <- c(bullets, sprintf(
    if (en) {
      "B&H up days %d / %d: summing (1−Exp_A)×r gives %+0.1f pp (cash drag %+0.1f, early exit %+0.1f, trim-when-rich %+0.1f). This sum ≠ compounded ending gap %+0.1f pp; residual %+0.1f pp = ending gap − sum (approximate, not a log-wealth identity)."
    } else {
      "B&H 上漲日 %d／%d：把 (1−Exp_A)×r 加總得 %+0.1f pp（現金拖累 %+0.1f、提前出場 %+0.1f、高估減碼 %+0.1f）。此加總 ≠ 複利終值差 %+0.1f pp；殘差 %+0.1f pp＝終值差−加總（近似，非對數財富恆等）。"
    },
    n_up, n_ret, 100 * additive_up,
    100 * cash_drag_contrib, 100 * early_contrib, 100 * overval_contrib,
    100 * shortfall_a, 100 * missed_trend
  ))

  if (identical(outcome, "behind") && is.finite(bh_term) && bh_term > 0.02) {
    why <- sprintf(if (en) "This run B&H ending wealth was positive (%+0.1f%%)." else "本次 B&H 終值為正（%+0.1f%%）。", 100 * bh_term)
    if (max_exp < 0.999) {
      why <- paste0(why, sprintf(if (en) " Max exposure %d%%, so even a full sleeve is under 100%%." else " 最大持股 %d%%，即使滿檔也不到 100%%。", max_exp_pct))
    }
    if (n_filter_fail > 0) {
      why <- paste0(why, if (en) " Filter-fail days stay flat, so up days count as cash drag." else " Filter 未過日為空手，上漲日會計入現金拖累。")
    }
    bullets <- c(bullets, why)
  }

  narrative_a <- paste(bullets, collapse = " ")
  narrative_b <- sprintf(
    if (en) {
      "Sentiment strategy average Exp_B %s. Vs fundamental, up days only: (Exp_A−Exp_B)×r trim %+0.1f pp; add %+0.1f pp."
    } else {
      "情緒策略平均 Exp_B %s。相對基本面、僅上漲日：(Exp_A−Exp_B)×r 減碼 %+0.1f pp；加碼 %+0.1f pp。"
    },
    pct0(avg_exp_b), 100 * sent_contrib, 100 * sent_boost_contrib
  )

  list(
    headline = headline,
    outcome = outcome,
    bullets = bullets,
    terminal = list(bh = bh_term, a = a_term, b = b_term,
                    shortfall_a = shortfall_a, shortfall_b = shortfall_b),
    components_a = list(
      cash_drag              = cash_drag_contrib,
      early_exit             = early_contrib,
      overvaluation_reduction = overval_contrib,
      additive_up            = additive_up,
      missed_trend           = missed_trend
    ),
    fractions_a = list(
      cash_drag              = frac(cash_drag_contrib),
      early_exit             = frac(early_contrib),
      overvaluation_reduction = frac(overval_contrib),
      missed_trend           = frac(missed_trend)
    ),
    avg_exp_a = avg_exp_a,
    avg_exp_b = avg_exp_b,
    cash_share_a = cash_share_a,
    max_exp = max_exp,
    n_days = n_ret,
    n_up_days = n_up,
    n_zero_a = n_zero_a,
    pct_zero_a = pct_zero_a,
    n_rebal = n_rebal,
    n_filter_fail = n_filter_fail,
    pct_rebal_fail = pct_rebal_fail,
    n_days_filter_fail = n_days_filter_fail,
    pct_days_filter_fail = pct_days_filter_fail,
    sentiment_reduction_b = sent_contrib,
    sentiment_boost_b = sent_boost_contrib,
    beat_bh_a = shortfall_a <= 0.001,
    narrative_a = narrative_a,
    narrative_b = narrative_b
  )
}

# ==========================================
# 2) Alpha dashboard (CAGR / Sharpe / MDD / Jensen alpha)
# ==========================================

.bv_perf <- function(dates, eq, rf_daily) {
  eq <- as.numeric(eq)
  ok <- is.finite(eq)
  eq <- eq[ok]; dates <- dates[ok]
  if (length(eq) < 20) {
    return(list(cagr = NA_real_, sharpe = NA_real_, mdd = NA_real_))
  }
  rets <- diff(eq) / head(eq, -1)
  rets <- rets[is.finite(rets)]
  mu <- mean(rets - rf_daily)
  sdv <- stats::sd(rets)
  sharpe <- if (isTRUE(sdv > 0)) (mu / sdv) * sqrt(252) else NA_real_
  peak <- cummax(eq); dd <- eq / peak - 1; mdd <- min(dd, na.rm = TRUE)
  yrs <- as.numeric(difftime(dates[length(dates)], dates[1], units = "days")) / 365.25
  cagr <- if (isTRUE(yrs > 0)) eq[length(eq)] ^ (1 / yrs) - 1 else NA_real_
  list(cagr = cagr, sharpe = sharpe, mdd = mdd)
}

#' Compute CAGR / Sharpe / MDD / ExcessReturn(vs BH) / JensenAlpha(vs Benchmark)
#' for BH, Strategy A, Strategy B.
compute_alpha_dashboard <- function(equity_df, rf_annual = 0.04) {
  stopifnot(is.data.frame(equity_df))
  if (!("Model_B" %in% colnames(equity_df)) && ("Trade_B" %in% colnames(equity_df))) {
    equity_df$Model_B <- equity_df$Trade_B
  }
  req <- c("Date", "Model_B", "BuyHold", "Benchmark")
  missing <- setdiff(req, colnames(equity_df))
  if (length(missing) > 0) stop("equity_df missing columns: ", paste(missing, collapse = ", "))
  # Mode A / Mode B strategy NAVs — never FV index.
  if (!("Trade_A" %in% colnames(equity_df))) stop("equity_df missing Trade_A")
  eq_a <- equity_df$Trade_A
  eq_b <- if ("Trade_B" %in% colnames(equity_df)) equity_df$Trade_B else equity_df$Model_B

  rf_d <- (1 + .bv_safe_num(rf_annual, 0.04)) ^ (1 / 252) - 1
  perf_bh <- .bv_perf(equity_df$Date, equity_df$BuyHold, rf_d)
  perf_a  <- .bv_perf(equity_df$Date, eq_a, rf_d)
  perf_b  <- .bv_perf(equity_df$Date, eq_b, rf_d)

  bh_term <- .bv_terminal_return(equity_df$BuyHold)
  a_term  <- .bv_terminal_return(eq_a)
  b_term  <- .bv_terminal_return(eq_b)

  # Jensen's alpha via CAPM on daily excess returns vs Benchmark.
  bench_ret <- .bv_daily_returns(equity_df$Benchmark) - rf_d
  jensen <- function(eq) {
    r <- .bv_daily_returns(eq) - rf_d
    n <- min(length(r), length(bench_ret))
    if (n < 40) return(NA_real_)
    r <- r[seq_len(n)]; b <- bench_ret[seq_len(n)]
    df <- data.frame(y = r, x = b)
    fit <- tryCatch(lm(y ~ x, data = df), error = function(e) NULL)
    if (is.null(fit)) return(NA_real_)
    alpha_d <- unname(stats::coef(fit)["(Intercept)"])
    (1 + alpha_d) ^ 252 - 1
  }
  alpha_bh <- jensen(equity_df$BuyHold)
  alpha_a  <- jensen(eq_a)
  alpha_b  <- jensen(eq_b)

  data.frame(
    Series = c("BuyHold", "StrategyA", "StrategyB"),
    CAGR   = c(perf_bh$cagr, perf_a$cagr, perf_b$cagr),
    Sharpe = c(perf_bh$sharpe, perf_a$sharpe, perf_b$sharpe),
    MaxDD  = c(perf_bh$mdd, perf_a$mdd, perf_b$mdd),
    ExcessReturn = c(0, .bv_safe_num(a_term, NA) - .bv_safe_num(bh_term, NA),
                     .bv_safe_num(b_term, NA) - .bv_safe_num(bh_term, NA)),
    JensenAlpha = c(alpha_bh, alpha_a, alpha_b),
    stringsAsFactors = FALSE
  )
}

# ==========================================
# 3) MOS effectiveness (bucketed forward returns)
# ==========================================

.bv_forward_return <- function(price_df, from_date, horizon_days) {
  price_df <- price_df[is.finite(price_df$Close) & !is.na(price_df$Date), , drop = FALSE]
  price_df <- price_df[order(price_df$Date), , drop = FALSE]
  if (nrow(price_df) < 2) return(NA_real_)
  price_df$Date <- as.Date(price_df$Date)
  from_date <- as.Date(from_date)
  idx0 <- which(price_df$Date >= from_date)[1]
  if (is.na(idx0)) return(NA_real_)
  target <- from_date + as.integer(horizon_days)
  idx1 <- which(price_df$Date >= target)[1]
  if (is.na(idx1)) return(NA_real_)
  p0 <- price_df$Close[idx0]; p1 <- price_df$Close[idx1]
  if (!is.finite(p0) || p0 <= 0 || !is.finite(p1)) return(NA_real_)
  p1 / p0 - 1
}

#' Bucket rebalance rows by MOS and compute forward 1Y / 3Y / 5Y returns.
validate_mos_effectiveness <- function(valuation_df, price_df) {
  if (is.null(valuation_df) || nrow(valuation_df) == 0) {
    return(data.frame(bucket = character(0), n = integer(0),
                      ret_1y = numeric(0), ret_3y = numeric(0), ret_5y = numeric(0),
                      stringsAsFactors = FALSE))
  }
  vd <- valuation_df[is.finite(valuation_df$mos), , drop = FALSE]
  if (nrow(vd) == 0) {
    return(data.frame(bucket = character(0), n = integer(0),
                      ret_1y = numeric(0), ret_3y = numeric(0), ret_5y = numeric(0),
                      stringsAsFactors = FALSE))
  }
  bucket <- ifelse(vd$mos > 0.50, ">50%",
             ifelse(vd$mos > 0.30, "30-50%",
              ifelse(vd$mos > 0.10, "10-30%", "<10%")))
  bucket <- factor(bucket, levels = c(">50%", "30-50%", "10-30%", "<10%"))

  ret1 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252),  numeric(1))
  ret3 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252*3), numeric(1))
  ret5 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252*5), numeric(1))

  agg <- function(v) tapply(v, bucket, function(x) mean(x, na.rm = TRUE))
  n_per <- as.integer(tapply(rep(1L, nrow(vd)), bucket, sum))

  out <- data.frame(
    bucket = levels(bucket),
    n = ifelse(is.na(n_per), 0L, n_per),
    ret_1y = as.numeric(agg(ret1)),
    ret_3y = as.numeric(agg(ret3)),
    ret_5y = as.numeric(agg(ret5)),
    stringsAsFactors = FALSE
  )
  out
}

# ==========================================
# 4) Fair-value edge (undervalued vs overvalued)
# ==========================================

#' Compare forward returns for CHEAP (MOS > 10%) vs other rebalances.
#' Cheap bucket is MOS only: mos = (FV − price) / FV > 0.1 (model above market).
validate_fair_value_edge <- function(valuation_df, price_df, locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    tryCatch(normalize_ui_locale(locale), error = function(e) "zh-TW")
  } else {
    as.character(locale %||% "zh-TW")[1]
  }
  en <- identical(loc, "en")
  if (is.null(valuation_df) || nrow(valuation_df) == 0) {
    return(list(
      table = data.frame(group = character(0), n = integer(0),
                         ret_1y = numeric(0), ret_3y = numeric(0), ret_5y = numeric(0),
                         stringsAsFactors = FALSE),
      answer = if (en) "Insufficient data" else "資料不足 / insufficient data",
      edge_1y = NA_real_, edge_3y = NA_real_, edge_5y = NA_real_
    ))
  }
  vd <- valuation_df
  # mos = (FV − price) / FV：正值＝模型價高於市價（相對便宜／有安全邊際）
  under <- is.finite(vd$mos) & vd$mos > 0.1
  grp <- ifelse(under, "undervalued_mos>10%", "not_undervalued")
  ret1 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252),  numeric(1))
  ret3 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252*3), numeric(1))
  ret5 <- vapply(vd$Date, function(d) .bv_forward_return(price_df, d, 252*5), numeric(1))

  agg <- function(v, g) tapply(v, g, function(x) mean(x, na.rm = TRUE))
  grp_f <- factor(grp, levels = c("undervalued_mos>10%", "not_undervalued"))
  n_per <- as.integer(tapply(rep(1L, nrow(vd)), grp_f, sum))

  tab <- data.frame(
    group = levels(grp_f),
    n = ifelse(is.na(n_per), 0L, n_per),
    ret_1y = as.numeric(agg(ret1, grp_f)),
    ret_3y = as.numeric(agg(ret3, grp_f)),
    ret_5y = as.numeric(agg(ret5, grp_f)),
    stringsAsFactors = FALSE
  )
  edge_1y <- tab$ret_1y[tab$group == "undervalued_mos>10%"] - tab$ret_1y[tab$group == "not_undervalued"]
  edge_3y <- tab$ret_3y[tab$group == "undervalued_mos>10%"] - tab$ret_3y[tab$group == "not_undervalued"]
  edge_5y <- tab$ret_5y[tab$group == "undervalued_mos>10%"] - tab$ret_5y[tab$group == "not_undervalued"]
  edge_1y <- if (length(edge_1y) == 0) NA_real_ else edge_1y
  edge_3y <- if (length(edge_3y) == 0) NA_real_ else edge_3y
  edge_5y <- if (length(edge_5y) == 0) NA_real_ else edge_5y

  ans <- if (is.finite(edge_1y) && edge_1y > 0) {
    sprintf(
      if (en) "Yes. The MOS>10%% bucket (model above market) beat the other bucket by %.1fpp on forward 1Y average." else "是。MOS>10%%（模型價高於市價）組 forward 1Y 平均高出 %.1fpp。",
      100 * edge_1y
    )
  } else if (is.finite(edge_1y)) {
    sprintf(
      if (en) "No. The MOS>10%% bucket did not win on 1Y; gap %.1fpp." else "否。MOS>10%% 組 1Y 未能勝出，差距 %.1fpp。",
      100 * edge_1y
    )
  } else if (en) {
    "Insufficient data to judge."
  } else {
    "資料不足以判斷。"
  }

  list(table = tab, answer = ans,
       edge_1y = edge_1y, edge_3y = edge_3y, edge_5y = edge_5y)
}

# ==========================================
# 5) MOS bucket → next-rebalance return stats / tip outlook
# ==========================================

.MOS_BUCKET_LEVELS <- c(
  "偏貴 MOS<-10%",
  "偏貴 MOS[-10%,0)",
  "近公允 MOS[0,10%)",
  "便宜 MOS[10%,30%)",
  "便宜 MOS[30%,50%)",
  "便宜 MOS≥50%"
)

.mos_bucket_label <- function(mos) {
  mos <- suppressWarnings(as.numeric(mos))
  out <- rep(NA_character_, length(mos))
  ok <- is.finite(mos)
  if (!any(ok)) return(out)
  m <- mos[ok]
  lab <- ifelse(m < -0.10, "偏貴 MOS<-10%",
         ifelse(m < 0, "偏貴 MOS[-10%,0)",
         ifelse(m < 0.10, "近公允 MOS[0,10%)",
         ifelse(m < 0.30, "便宜 MOS[10%,30%)",
         ifelse(m < 0.50, "便宜 MOS[30%,50%)", "便宜 MOS≥50%")))))
  out[ok] <- lab
  out
}

#' Empirical next-rebalance return stats by MOS bucket (ticker-local history).
#'
#' For each rebalance t with finite MOS and price, R_{t→t+1} = P_{t+1}/P_t − 1.
#' @return data.frame with bucket counts, up/down probs, mean/median magnitudes
summarize_mos_next_period_stats <- function(valuation_df) {
  empty <- data.frame(
    bucket = .MOS_BUCKET_LEVELS,
    n = 0L,
    n_up = 0L,
    n_down = 0L,
    n_flat = 0L,
    p_up = NA_real_,
    p_down = NA_real_,
    mean_ret = NA_real_,
    median_ret = NA_real_,
    mean_up = NA_real_,
    mean_down = NA_real_,
    stringsAsFactors = FALSE
  )
  if (is.null(valuation_df) || !is.data.frame(valuation_df) || nrow(valuation_df) < 2) {
    return(empty)
  }
  need <- c("Date", "hist_price", "mos")
  if (!all(need %in% names(valuation_df))) return(empty)
  vd <- valuation_df[order(valuation_df$Date), , drop = FALSE]
  vd <- vd[is.finite(vd$mos) & is.finite(vd$hist_price) & vd$hist_price > 0, , drop = FALSE]
  if (nrow(vd) < 2) return(empty)

  n <- nrow(vd)
  next_ret <- rep(NA_real_, n)
  next_ret[seq_len(n - 1)] <- vd$hist_price[seq_len(n - 1) + 1] / vd$hist_price[seq_len(n - 1)] - 1
  # last row has no next period
  use <- is.finite(next_ret)
  if (!any(use)) return(empty)

  bucket <- factor(.mos_bucket_label(vd$mos[use]), levels = .MOS_BUCKET_LEVELS)
  r <- next_ret[use]

  agg_one <- function(idx) {
    x <- r[idx]
    x <- x[is.finite(x)]
    n_x <- length(x)
    if (n_x < 1) {
      return(list(n = 0L, n_up = 0L, n_down = 0L, n_flat = 0L,
                  p_up = NA_real_, p_down = NA_real_,
                  mean_ret = NA_real_, median_ret = NA_real_,
                  mean_up = NA_real_, mean_down = NA_real_))
    }
    n_up <- sum(x > 0)
    n_down <- sum(x < 0)
    n_flat <- sum(x == 0)
    list(
      n = as.integer(n_x),
      n_up = as.integer(n_up),
      n_down = as.integer(n_down),
      n_flat = as.integer(n_flat),
      p_up = n_up / n_x,
      p_down = n_down / n_x,
      mean_ret = mean(x),
      median_ret = stats::median(x),
      mean_up = if (n_up > 0) mean(x[x > 0]) else NA_real_,
      mean_down = if (n_down > 0) mean(x[x < 0]) else NA_real_
    )
  }

  rows <- lapply(seq_along(.MOS_BUCKET_LEVELS), function(i) {
    lev <- .MOS_BUCKET_LEVELS[[i]]
    idx <- which(as.character(bucket) == lev)
    s <- agg_one(idx)
    data.frame(
      bucket = lev,
      n = s$n, n_up = s$n_up, n_down = s$n_down, n_flat = s$n_flat,
      p_up = s$p_up, p_down = s$p_down,
      mean_ret = s$mean_ret, median_ret = s$median_ret,
      mean_up = s$mean_up, mean_down = s$mean_down,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Map current MOS into historical bucket outlook.
lookup_mos_bucket_outlook <- function(mos_now, stats_df) {
  mos_now <- .bv_safe_num(mos_now, NA_real_)
  empty <- list(
    mos_now = mos_now,
    bucket = NA_character_,
    n = 0L,
    p_up = NA_real_,
    p_down = NA_real_,
    mean_ret = NA_real_,
    median_ret = NA_real_,
    mean_up = NA_real_,
    mean_down = NA_real_,
    small_sample = TRUE,
    note = "資料不足"
  )
  if (!is.finite(mos_now) || is.null(stats_df) || !is.data.frame(stats_df) || nrow(stats_df) < 1) {
    return(empty)
  }
  b <- .mos_bucket_label(mos_now)[1]
  hit <- stats_df[as.character(stats_df$bucket) == b, , drop = FALSE]
  if (nrow(hit) < 1) return(empty)
  n <- as.integer(hit$n[1])
  small <- !is.finite(n) || n < 5L
  note <- if (small) {
    sprintf("樣本 n=%d＜5，僅供參考（Yahoo 年報深度有限）。", max(0L, n))
  } else {
    sprintf("樣本 n=%d（該股自身季頻再平衡歷史）。", n)
  }
  list(
    mos_now = mos_now,
    bucket = b,
    n = n,
    p_up = .bv_safe_num(hit$p_up[1], NA_real_),
    p_down = .bv_safe_num(hit$p_down[1], NA_real_),
    mean_ret = .bv_safe_num(hit$mean_ret[1], NA_real_),
    median_ret = .bv_safe_num(hit$median_ret[1], NA_real_),
    mean_up = .bv_safe_num(hit$mean_up[1], NA_real_),
    mean_down = .bv_safe_num(hit$mean_down[1], NA_real_),
    small_sample = small,
    note = note
  )
}

#' Expanding-window next-period **actual market-price** up/down probability.
#'
#' **Target:** Q1 actual stock return R = (P_{t+1}−P_t)/P_t on `hist_price`
#' (not FV / valuation level).
#'
#' **Feature:** relationship between Replay FV and actual price at each date —
#' MOS_t = (FV_t − P_t) / FV_t (PIT Replay model, then-available data only).
#'
#' **Strict no look-ahead:** at measurable tip Date_i, training pairs are only
#' those with Date_{j+1} ≤ Date_i (return fully realized by the tip). Never uses
#' prices, MOS, or returns from dates after Date_i to form P(up)/P(down) at i.
#'
#' Methods: MOS-bucket conditional odds when n_bucket adequate; else blend /
#' unconditional expanding-window prior on the same causal history.
#'
#' @param valuation_df rows with Date, hist_price, mos (fair_value optional)
#' @param min_bucket_n minimum prior pairs in the same MOS bucket to use pure bucket odds
#' @param min_base_n minimum prior pairs to trust unconditional odds
#' @param prior_strength pseudo-count weight for blending bucket → base when bucket n is thin
#' @return data.frame one row per valuation date (incl. terminal tip without next return)
build_hfv_direction_forecasts <- function(valuation_df,
                                          min_bucket_n = 3L,
                                          min_base_n = 5L,
                                          prior_strength = 3) {
  min_bucket_n <- max(1L, as.integer(min_bucket_n)[1])
  min_base_n <- max(1L, as.integer(min_base_n)[1])
  prior_strength <- max(0, as.numeric(prior_strength)[1])
  empty <- data.frame(
    Date = as.Date(character()),
    mos = numeric(),
    bucket = character(),
    n_prior = integer(),
    n_bucket = integer(),
    p_up_base = numeric(),
    p_down_base = numeric(),
    p_up_bucket = numeric(),
    p_down_bucket = numeric(),
    mean_ret_bucket = numeric(),
    median_ret_bucket = numeric(),
    mean_ret_base = numeric(),
    median_ret_base = numeric(),
    p_up_hat = numeric(),
    p_down_hat = numeric(),
    method = character(),
    small_sample = logical(),
    has_next = logical(),
    ret_next = numeric(),
    realized_up = logical(),
    stringsAsFactors = FALSE
  )
  if (is.null(valuation_df) || !is.data.frame(valuation_df) || nrow(valuation_df) < 1) {
    return(empty)
  }
  need <- c("Date", "hist_price", "mos")
  if (!all(need %in% names(valuation_df))) return(empty)
  vd <- valuation_df[order(valuation_df$Date), , drop = FALSE]
  vd <- vd[is.finite(vd$mos) & is.finite(vd$hist_price) & vd$hist_price > 0, , drop = FALSE]
  if (nrow(vd) < 1) return(empty)

  n <- nrow(vd)
  dates <- as.Date(vd$Date)
  next_ret <- rep(NA_real_, n)
  date_next <- as.Date(rep(NA, n))
  if (n >= 2L) {
    idx <- seq_len(n - 1L)
    next_ret[idx] <- vd$hist_price[idx + 1L] / vd$hist_price[idx] - 1
    date_next[idx] <- dates[idx + 1L]
  }
  buckets <- .mos_bucket_label(vd$mos)

  out_rows <- vector("list", n)
  for (i in seq_len(n)) {
    tip_date <- dates[i]
    # Causal prior pairs: return from j→j+1 fully realized by tip (Date_{j+1} ≤ Date_i).
    # Equivalently j < i on a sorted date index — never j ≥ i (would use future prices).
    prior_j <- if (i >= 2L) seq_len(i - 1L) else integer(0)
    if (length(prior_j) > 0L) {
      realized_by_tip <- is.finite(next_ret[prior_j]) &
        !is.na(date_next[prior_j]) &
        date_next[prior_j] <= tip_date
      prior_j <- prior_j[realized_by_tip]
    }
    r_prior <- next_ret[prior_j]
    ok_prior <- is.finite(r_prior)
    n_prior <- sum(ok_prior)
    p_up_base <- NA_real_
    p_down_base <- NA_real_
    mean_ret_base <- NA_real_
    median_ret_base <- NA_real_
    if (n_prior > 0L) {
      rp <- r_prior[ok_prior]
      p_up_base <- mean(rp > 0)
      p_down_base <- mean(rp < 0)
      mean_ret_base <- mean(rp)
      median_ret_base <- stats::median(rp)
    }

    b_i <- buckets[i]
    n_bucket <- 0L
    p_up_bucket <- NA_real_
    p_down_bucket <- NA_real_
    mean_ret_bucket <- NA_real_
    median_ret_bucket <- NA_real_
    if (n_prior > 0L && !is.na(b_i)) {
      # Feature at start of each prior pair only (MOS_j known at Date_j ≤ tip)
      b_prior <- buckets[prior_j][ok_prior]
      hit <- which(b_prior == b_i)
      n_bucket <- length(hit)
      if (n_bucket > 0L) {
        rh <- r_prior[ok_prior][hit]
        p_up_bucket <- mean(rh > 0)
        p_down_bucket <- mean(rh < 0)
        mean_ret_bucket <- mean(rh)
        median_ret_bucket <- stats::median(rh)
      }
    }

    method <- "none"
    p_up_hat <- NA_real_
    p_down_hat <- NA_real_
    if (n_bucket >= min_bucket_n && is.finite(p_up_bucket)) {
      p_up_hat <- p_up_bucket
      p_down_hat <- p_down_bucket
      method <- "mos_bucket"
    } else if (n_bucket > 0L && n_prior >= min_base_n &&
               is.finite(p_up_bucket) && is.finite(p_up_base)) {
      w <- n_bucket + prior_strength
      p_up_hat <- (n_bucket * p_up_bucket + prior_strength * p_up_base) / w
      p_down_hat <- (n_bucket * p_down_bucket + prior_strength * p_down_base) / w
      method <- "blend"
    } else if (n_prior >= min_base_n && is.finite(p_up_base)) {
      p_up_hat <- p_up_base
      p_down_hat <- p_down_base
      method <- "unconditional"
    }

    # Renormalize up/down to sum ≤ 1 if both finite (flat mass = residual)
    if (is.finite(p_up_hat) && is.finite(p_down_hat)) {
      s2 <- p_up_hat + p_down_hat
      if (is.finite(s2) && s2 > 1) {
        p_up_hat <- p_up_hat / s2
        p_down_hat <- p_down_hat / s2
      }
    }

    # ret_next / realized_up are labels for later evaluation only — never enter p_up_hat
    r_i <- next_ret[i]
    out_rows[[i]] <- data.frame(
      Date = vd$Date[i],
      mos = as.numeric(vd$mos[i]),
      bucket = if (is.na(b_i)) NA_character_ else b_i,
      n_prior = as.integer(n_prior),
      n_bucket = as.integer(n_bucket),
      p_up_base = p_up_base,
      p_down_base = p_down_base,
      p_up_bucket = p_up_bucket,
      p_down_bucket = p_down_bucket,
      mean_ret_bucket = mean_ret_bucket,
      median_ret_bucket = median_ret_bucket,
      mean_ret_base = mean_ret_base,
      median_ret_base = median_ret_base,
      p_up_hat = p_up_hat,
      p_down_hat = p_down_hat,
      method = method,
      small_sample = isTRUE(n_prior < min_base_n) || isTRUE(n_bucket < min_bucket_n),
      has_next = is.finite(r_i),
      ret_next = r_i,
      realized_up = if (is.finite(r_i)) isTRUE(r_i > 0) else NA,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out_rows)
}

#' Causal MOS-bucket outlook at the measurable tip (no future-pair leakage).
#'
#' Built from [build_hfv_direction_forecasts] tip row — expanding-window priors
#' only — never from full-sample `summarize_mos_next_period_stats`.
causal_mos_outlook_from_forecast <- function(forecast_df, locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    normalize_ui_locale(locale)
  } else {
    loc0 <- tolower(trimws(as.character(locale %||% "zh-TW")[1]))
    if (loc0 %in% c("en", "en-us", "english")) "en" else "zh-TW"
  }
  empty <- list(
    mos_now = NA_real_,
    bucket = NA_character_,
    n = 0L,
    p_up = NA_real_,
    p_down = NA_real_,
    mean_ret = NA_real_,
    median_ret = NA_real_,
    mean_up = NA_real_,
    mean_down = NA_real_,
    small_sample = TRUE,
    causal = TRUE,
    note = if (identical(loc, "en")) {
      "Insufficient causal prior pairs at tip."
    } else {
      "可衡量時刻尚無足夠因果先驗配對。"
    }
  )
  tip <- tip_hfv_direction_forecast(forecast_df, locale = loc)
  if (!is.finite(tip$p_up_hat) && !is.finite(tip$mos)) return(empty)
  # Prefer tip row magnitudes from forecast table
  tip_row <- NULL
  if (!is.null(forecast_df) && is.data.frame(forecast_df) && nrow(forecast_df) > 0L) {
    ok <- is.finite(forecast_df$p_up_hat)
    tip_row <- if (any(ok)) {
      forecast_df[ok, , drop = FALSE][sum(ok), , drop = FALSE]
    } else {
      forecast_df[nrow(forecast_df), , drop = FALSE]
    }
  }
  n_b <- as.integer(tip$n_bucket %||% 0L)
  n_p <- as.integer(tip$n_prior %||% 0L)
  # Display bucket-conditional stats when available; else unconditional causal prior
  use_bucket <- is.finite(.bv_safe_num(tip_row$p_up_bucket[1], NA_real_)) && n_b > 0L
  p_up <- if (use_bucket) tip_row$p_up_bucket[1] else tip$p_up_base
  p_down <- if (use_bucket) tip_row$p_down_bucket[1] else tip_row$p_down_base[1]
  mean_ret <- if (use_bucket) tip_row$mean_ret_bucket[1] else tip_row$mean_ret_base[1]
  median_ret <- if (use_bucket) tip_row$median_ret_bucket[1] else tip_row$median_ret_base[1]
  n_show <- if (use_bucket) n_b else n_p
  small <- isTRUE(tip$small_sample) || n_show < 5L
  note <- if (identical(loc, "en")) {
    sprintf(
      "Causal expanding-window only (Date_next ≤ tip). Bucket prior n=%d · all prior n=%d — no future-pair backfill.",
      n_b, n_p
    )
  } else {
    sprintf(
      "僅擴張窗因果先驗（Date下一期≤可衡量時刻）。同組先驗 n＝%d · 總先驗 n＝%d——不以未來配對回推。",
      n_b, n_p
    )
  }
  list(
    mos_now = .bv_safe_num(tip$mos, NA_real_),
    bucket = as.character(tip$bucket %||% NA_character_),
    n = as.integer(n_show),
    p_up = .bv_safe_num(p_up, NA_real_),
    p_down = .bv_safe_num(p_down, NA_real_),
    mean_ret = .bv_safe_num(mean_ret, NA_real_),
    median_ret = .bv_safe_num(median_ret, NA_real_),
    mean_up = NA_real_,
    mean_down = NA_real_,
    small_sample = small,
    causal = TRUE,
    note = note
  )
}

#' Tip (latest measurable) next-period direction forecast from [build_hfv_direction_forecasts].
#'
#' @param locale `"en"` or `"zh-TW"` for tip note wording
tip_hfv_direction_forecast <- function(forecast_df, locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    normalize_ui_locale(locale)
  } else {
    loc0 <- tolower(trimws(as.character(locale %||% "zh-TW")[1]))
    if (loc0 %in% c("en", "en-us", "english")) "en" else "zh-TW"
  }
  empty <- list(
    Date = as.Date(NA),
    mos = NA_real_,
    bucket = NA_character_,
    n_prior = 0L,
    n_bucket = 0L,
    p_up_hat = NA_real_,
    p_down_hat = NA_real_,
    p_up_base = NA_real_,
    method = "none",
    small_sample = TRUE,
    note = if (identical(loc, "en")) {
      "Insufficient data."
    } else {
      "資料不足"
    }
  )
  if (is.null(forecast_df) || !is.data.frame(forecast_df) || nrow(forecast_df) < 1) {
    return(empty)
  }
  # Prefer latest row with a finite forecast; else last row
  ok <- is.finite(forecast_df$p_up_hat)
  tip <- if (any(ok)) {
    forecast_df[ok, , drop = FALSE][sum(ok), , drop = FALSE]
  } else {
    forecast_df[nrow(forecast_df), , drop = FALSE]
  }
  method <- as.character(tip$method[1])
  nb <- as.integer(tip$n_bucket[1])
  np <- as.integer(tip$n_prior[1])
  note <- if (identical(loc, "en")) {
    switch(
      method,
      mos_bucket = sprintf(
        "Replay FV × actual price (MOS) → next actual market P(up). Causal expanding-window only (Date_next ≤ tip); bucket prior n=%d · all prior n=%d — no future backfill.",
        nb, np
      ),
      blend = sprintf(
        "Replay FV × actual price → next actual market P(up). Thin causal bucket (n=%d); blended with unconditional prior (n=%d). No future-pair backfill.",
        nb, np
      ),
      unconditional = sprintf(
        "Replay FV × actual price → next actual market P(up). Causal unconditional expanding-window P(up) (n=%d). No future-pair backfill.",
        np
      ),
      "No causal prior pairs at a measurable tip yet — cannot form next actual market-price odds."
    )
  } else {
    switch(
      method,
      mos_bucket = sprintf(
        "復盤估值×實際股價（MOS）→ 下期實際市價漲跌機率。僅擴張窗因果先驗（Date下一期≤可衡量時刻）；同組 n＝%d · 總先驗 n＝%d——禁止未來資料回推。",
        nb, np
      ),
      blend = sprintf(
        "復盤估值×實際股價→下期實際市價漲跌機率。因果同組偏薄（n＝%d），已與無條件先驗（n＝%d）混合。禁止未來配對回推。",
        nb, np
      ),
      unconditional = sprintf(
        "復盤估值×實際股價→下期實際市價漲跌機率。擴張窗無條件因果上漲頻率（n＝%d）。禁止未來配對回推。",
        np
      ),
      "尚無可衡量時刻的因果先驗配對，無法給出下一期實際市價漲跌機率。"
    )
  }
  list(
    Date = tip$Date[1],
    mos = .bv_safe_num(tip$mos[1], NA_real_),
    bucket = as.character(tip$bucket[1]),
    n_prior = np,
    n_bucket = nb,
    p_up_hat = .bv_safe_num(tip$p_up_hat[1], NA_real_),
    p_down_hat = .bv_safe_num(tip$p_down_hat[1], NA_real_),
    p_up_base = .bv_safe_num(tip$p_up_base[1], NA_real_),
    method = method,
    small_sample = isTRUE(tip$small_sample[1]),
    note = note
  )
}

# ==========================================
# 6) Price vs FV_t: next-period converge / diverge (no return framing)
# ==========================================

#' Pair each valuation date t with next realized market price vs theoretical FV_t.
#'
#' This is **historical fundamental vs market validation**, not a trading backtest.
#' Primary (Q2 / PIT replay shrink method): distance change
#'   |P_t−FV_t| vs |P_{t+1}−FV_t| → 趨近（縮小）／遠離（擴大）／持平.
#'   Higher 趨近 rate ⇒ model FV and next price more often close the gap in-sample.
#' Secondary: P_{t+1} vs FV_t → 之上／之下／持平; gap_next = (P_{t+1}−FV_t)/FV_t.
build_fv_convergence_pairs <- function(valuation_df) {
  empty <- data.frame(
    Date = as.Date(character()),
    Date_next = as.Date(character()),
    price = numeric(),
    price_next = numeric(),
    fair_value = numeric(),
    dist = numeric(),
    dist_next = numeric(),
    delta_dist = numeric(),
    gap_next = numeric(),
    ret_next = numeric(),
    outcome = character(),
    vs_fv = character(),
    dir_price = character(),
    fallback_keys = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(valuation_df) || !is.data.frame(valuation_df) || nrow(valuation_df) < 2) {
    return(empty)
  }
  need <- c("Date", "hist_price", "fair_value")
  if (!all(need %in% names(valuation_df))) return(empty)
  vd <- valuation_df[order(valuation_df$Date), , drop = FALSE]
  ok <- is.finite(vd$hist_price) & vd$hist_price > 0 &
    is.finite(vd$fair_value) & vd$fair_value > 0
  vd <- vd[ok, , drop = FALSE]
  if (nrow(vd) < 2) return(empty)

  n <- nrow(vd)
  price <- vd$hist_price
  fv <- vd$fair_value
  price_next <- c(price[-1], NA_real_)
  date_next <- c(vd$Date[-1], as.Date(NA))
  dist <- abs(price - fv)
  dist_next <- abs(price_next - fv)
  delta <- dist_next - dist
  gap_next <- (price_next - fv) / fv
  ret_next <- (price_next - price) / price
  outcome <- ifelse(!is.finite(delta), NA_character_,
             ifelse(delta < 0, "趨近",
             ifelse(delta > 0, "遠離", "持平")))
  vs_fv <- ifelse(!is.finite(price_next), NA_character_,
           ifelse(price_next > fv, "之上",
           ifelse(price_next < fv, "之下", "持平")))
  dir_price <- ifelse(!is.finite(ret_next), NA_character_,
               ifelse(ret_next > 0, "漲",
               ifelse(ret_next < 0, "跌", "平")))
  fb <- if ("fallback_keys" %in% names(vd)) {
    as.character(vd$fallback_keys)
  } else {
    rep("", n)
  }
  use <- is.finite(price_next) & !is.na(vs_fv)
  data.frame(
    Date = vd$Date[use],
    Date_next = date_next[use],
    price = price[use],
    price_next = price_next[use],
    fair_value = fv[use],
    dist = dist[use],
    dist_next = dist_next[use],
    delta_dist = delta[use],
    gap_next = gap_next[use],
    ret_next = ret_next[use],
    outcome = outcome[use],
    vs_fv = vs_fv[use],
    dir_price = dir_price[use],
    fallback_keys = fb[use],
    stringsAsFactors = FALSE
  )
}

#' Aggregate which hist params used 預設／fallback across valuation rows.
#'
#' Messaging is **model-neutral**: report that shared system defaults / fallbacks
#' were used; do **not** steer users to a specific model settings panel (e.g. DCF).
#'
#' @param locale `"en"` or `"zh-TW"` for label／note wording
summarize_hist_param_fallbacks <- function(valuation_df, locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    normalize_ui_locale(locale)
  } else {
    loc0 <- tolower(trimws(as.character(locale %||% "zh-TW")[1]))
    if (loc0 %in% c("en", "en-us", "english")) "en" else "zh-TW"
  }
  guide <- if (exists(".hist_param_guide", mode = "function")) {
    .hist_param_guide(loc)
  } else {
    data.frame(
      key = character(), label = character(), scope = character(),
      stringsAsFactors = FALSE
    )
  }
  # Backward compat if an older guide still exposes `tab`
  if (!("scope" %in% names(guide)) && ("tab" %in% names(guide))) {
    guide$scope <- guide$tab
  }
  empty_note <- if (identical(loc, "en")) {
    "No valuation rows available to check defaults / fallbacks."
  } else {
    "尚無估值列可檢查預設／fallback。"
  }
  empty <- list(
    any_fallback = FALSE,
    items = data.frame(
      key = character(), label = character(), scope = character(),
      src = character(), src_label = character(), n_rows = integer(),
      stringsAsFactors = FALSE
    ),
    note = empty_note
  )
  if (is.null(valuation_df) || !is.data.frame(valuation_df) || nrow(valuation_df) < 1) {
    return(empty)
  }
  vd <- valuation_df
  if ("session_tip" %in% names(vd)) {
    is_tip <- vapply(seq_len(nrow(vd)), function(i) isTRUE(vd$session_tip[i]), logical(1))
    hist_vd <- vd[!is_tip, , drop = FALSE]
    if (nrow(hist_vd) < 1L) hist_vd <- vd
  } else {
    hist_vd <- vd
  }
  src_cols <- c(
    g = "src_g", n_years = "src_n_years", rd = "src_rd", tax = "src_tax",
    pb_mid = "src_pb_mid", rf = "src_rf", rm = "src_rm", beta = "src_beta"
  )
  items <- list()
  for (i in seq_len(nrow(guide))) {
    k <- guide$key[i]
    col <- src_cols[[k]]
    if (is.null(col) || !col %in% names(hist_vd)) next
    srcs <- as.character(hist_vd[[col]])
    fb_mask <- if (exists(".hist_is_fallback_src", mode = "function")) {
      .hist_is_fallback_src(srcs)
    } else {
      srcs %in% c("app_defaults", "session", "statutory", "hard_default")
    }
    if (!any(fb_mask, na.rm = TRUE)) next
    fb_srcs <- srcs[fb_mask & !is.na(srcs) & nzchar(srcs)]
    # Dominant fallback source among flagged rows
    tab <- sort(table(fb_srcs), decreasing = TRUE)
    src_dom <- if (length(tab) > 0) names(tab)[1] else "app_defaults"
    src_lab <- if (exists(".hist_src_label", mode = "function")) {
      .hist_src_label(src_dom, loc)
    } else if (exists(".hist_src_label_zh", mode = "function")) {
      .hist_src_label_zh(src_dom)
    } else {
      src_dom
    }
    items[[length(items) + 1L]] <- data.frame(
      key = k,
      label = guide$label[i],
      scope = guide$scope[i],
      src = src_dom,
      src_label = src_lab,
      n_rows = as.integer(sum(fb_mask, na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
  }
  if (length(items) < 1L) {
    empty$note <- if (identical(loc, "en")) {
      "Hist-point parameters came from then-available fundamentals / Justified / market series (no system default / Session fallback detected in this window)."
    } else {
      "歷史點參數皆來自當時財報／Justified／市場序列（本視窗未偵測到系統預設／Session fallback）。"
    }
    empty$any_fallback <- FALSE
    return(empty)
  }
  out <- do.call(rbind, items)
  rownames(out) <- NULL
  list(
    any_fallback = TRUE,
    items = out,
    note = if (identical(loc, "en")) {
      paste0(
        "Principle: hist points prefer then-available data. ",
        "The parameters below used shared system defaults / fallbacks ",
        "(e.g. APP_DEFAULTS)—not confirmed rebalance-day values. ",
        "This notice is model-neutral and does not require opening a specific valuation-model panel."
      )
    } else {
      paste0(
        "原則：歷史點應優先使用當時可得資料。",
        "下列參數在部分或全部估值點改用系統／共用預設或 fallback（例如 APP_DEFAULTS），",
        "而非該再平衡日的確認值。此提醒為模型中性說明，並非要求開啟特定估值模型分頁。"
      )
    }
  )
}

# ==========================================
# 6b) HFV scenario taxonomy (educational; not a trade ticket)
# ==========================================
#
# Successive valuation dates (前期 → 當期) with single-replay-model FV + prices:
#   價值錯位 mispricing = FV_curr − Price_curr   (also MOS = (FV−P)/FV)
#   基本面動能 fv_mom     = FV_curr − FV_prev
#   價格動能   px_mom     = Price_curr − Price_prev
#
# Four historical scenarios (engineering-heuristic bands; not academic standards):
#   A 錯殺黃金坑: FV↑, Price↓, Price ≪ FV
#   B 戴維斯雙擊: FV↑, Price↑, Price ≈ FV
#   C 價值陷阱:   FV↓, Price↓, Price < FV
#   D 泡沫炒作:   FV≤flat, Price strong↑, Price ≫ FV
# Unmatched pairs → "other".

.HFV_SCENARIO_CODES <- c("A", "B", "C", "D", "other")

#' Default HFV scenario threshold heuristics (relative / MOS bands).
#'
#' Investor-tunable via MOS Assumptions tab (percent UI → decimals here).
#' When APP_DEFAULTS / session overrides exist, prefer [mos_assumptions_hfv_thr].
hfv_scenario_threshold_defaults <- function() {
  if (exists("mos_assumptions_hfv_thr", mode = "function")) {
    tryCatch(
      return(mos_assumptions_hfv_thr(input = NULL)),
      error = function(e) NULL
    )
  }
  list(
    momentum_flat_band = 0.02,  # |Δ|/prev ≤ 2% → flat
    price_strong_up = 0.05,     # Price≫ momentum for D: ≥ +5%
    mos_near = 0.10,            # |MOS| ≤ 10% → Price ≈ FV
    mos_deep_cheap = 0.20,      # MOS ≥ 20% → Price ≪ FV
    mos_deep_rich = -0.20       # MOS ≤ −20% → Price ≫ FV
  )
}

.hfv_rel_dir <- function(prev, curr, flat_band = 0.02) {
  prev <- suppressWarnings(as.numeric(prev)[1])
  curr <- suppressWarnings(as.numeric(curr)[1])
  flat_band <- suppressWarnings(as.numeric(flat_band)[1])
  if (!is.finite(prev) || !is.finite(curr) || prev <= 0 || !is.finite(flat_band)) {
    return(NA_character_)
  }
  r <- (curr - prev) / prev
  if (!is.finite(r)) return(NA_character_)
  if (abs(r) <= flat_band) "flat" else if (r > 0) "up" else "down"
}

#' Classify one period pair into HFV scenario code A/B/C/D/other.
#'
#' @param fv_prev,fv_curr Fair values at Date_t / Date_{t+1} (replay model)
#' @param price_prev,price_curr Market prices at the same dates
#' @param thr Threshold list from [hfv_scenario_threshold_defaults]
classify_hfv_scenario <- function(fv_prev, fv_curr, price_prev, price_curr,
                                  thr = hfv_scenario_threshold_defaults()) {
  if (is.null(thr)) thr <- list()
  thr <- utils::modifyList(hfv_scenario_threshold_defaults(), as.list(thr))
  fv_prev <- .bv_safe_num(fv_prev, NA_real_)
  fv_curr <- .bv_safe_num(fv_curr, NA_real_)
  price_prev <- .bv_safe_num(price_prev, NA_real_)
  price_curr <- .bv_safe_num(price_curr, NA_real_)
  if (!is.finite(fv_prev) || !is.finite(fv_curr) || fv_prev <= 0 || fv_curr <= 0 ||
      !is.finite(price_prev) || !is.finite(price_curr) ||
      price_prev <= 0 || price_curr <= 0) {
    return(NA_character_)
  }
  mos <- (fv_curr - price_curr) / fv_curr
  fv_dir <- .hfv_rel_dir(fv_prev, fv_curr, thr$momentum_flat_band)
  px_dir <- .hfv_rel_dir(price_prev, price_curr, thr$momentum_flat_band)
  px_rel <- (price_curr - price_prev) / price_prev
  if (!is.finite(mos) || is.na(fv_dir) || is.na(px_dir) || !is.finite(px_rel)) {
    return(NA_character_)
  }

  # A 錯殺黃金坑: FV↑, Price↓, Price ≪ FV
  if (identical(fv_dir, "up") && identical(px_dir, "down") &&
      mos >= thr$mos_deep_cheap) {
    return("A")
  }
  # B 戴維斯雙擊: FV↑, Price↑, Price ≈ FV
  if (identical(fv_dir, "up") && identical(px_dir, "up") &&
      abs(mos) <= thr$mos_near) {
    return("B")
  }
  # C 價值陷阱: FV↓, Price↓, Price < FV (any positive MOS)
  if (identical(fv_dir, "down") && identical(px_dir, "down") && mos > 0) {
    return("C")
  }
  # D 泡沫炒作: FV≤flat (not up), Price strong↑, Price ≫ FV
  if (!identical(fv_dir, "up") && px_rel >= thr$price_strong_up &&
      mos <= thr$mos_deep_rich) {
    return("D")
  }
  "other"
}

#' Build successive-date HFV scenario pairs from valuation_df (replay FV + prices).
#'
#' Each row is (Date_t = 前期, Date_next = 當期) with three signals and scenario code.
build_hfv_scenario_pairs <- function(valuation_df,
                                     thr = hfv_scenario_threshold_defaults()) {
  empty <- data.frame(
    Date = as.Date(character()),
    Date_next = as.Date(character()),
    fv_prev = numeric(),
    fv_curr = numeric(),
    price_prev = numeric(),
    price_curr = numeric(),
    mispricing = numeric(),
    mos_curr = numeric(),
    fv_momentum = numeric(),
    fv_momentum_rel = numeric(),
    price_momentum = numeric(),
    price_momentum_rel = numeric(),
    fv_dir = character(),
    price_dir = character(),
    scenario = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(valuation_df) || !is.data.frame(valuation_df) || nrow(valuation_df) < 2) {
    return(empty)
  }
  need <- c("Date", "hist_price", "fair_value")
  if (!all(need %in% names(valuation_df))) return(empty)
  if (is.null(thr)) thr <- list()
  thr <- utils::modifyList(hfv_scenario_threshold_defaults(), as.list(thr))
  vd <- valuation_df[order(valuation_df$Date), , drop = FALSE]
  ok <- is.finite(vd$hist_price) & vd$hist_price > 0 &
    is.finite(vd$fair_value) & vd$fair_value > 0
  vd <- vd[ok, , drop = FALSE]
  if (nrow(vd) < 2) return(empty)

  n <- nrow(vd)
  fv_prev <- vd$fair_value[-n]
  fv_curr <- vd$fair_value[-1]
  price_prev <- vd$hist_price[-n]
  price_curr <- vd$hist_price[-1]
  date_prev <- vd$Date[-n]
  date_next <- vd$Date[-1]
  mos_curr <- (fv_curr - price_curr) / fv_curr
  fv_mom <- fv_curr - fv_prev
  fv_mom_rel <- fv_mom / fv_prev
  px_mom <- price_curr - price_prev
  px_mom_rel <- px_mom / price_prev
  fv_dir <- vapply(seq_along(fv_prev), function(i) {
    .hfv_rel_dir(fv_prev[i], fv_curr[i], thr$momentum_flat_band)
  }, character(1))
  price_dir <- vapply(seq_along(price_prev), function(i) {
    .hfv_rel_dir(price_prev[i], price_curr[i], thr$momentum_flat_band)
  }, character(1))
  scenario <- vapply(seq_along(fv_prev), function(i) {
    classify_hfv_scenario(
      fv_prev[i], fv_curr[i], price_prev[i], price_curr[i], thr = thr
    )
  }, character(1))
  data.frame(
    Date = date_prev,
    Date_next = date_next,
    fv_prev = fv_prev,
    fv_curr = fv_curr,
    price_prev = price_prev,
    price_curr = price_curr,
    mispricing = fv_curr - price_curr,
    mos_curr = mos_curr,
    fv_momentum = fv_mom,
    fv_momentum_rel = fv_mom_rel,
    price_momentum = px_mom,
    price_momentum_rel = px_mom_rel,
    fv_dir = fv_dir,
    price_dir = price_dir,
    scenario = scenario,
    stringsAsFactors = FALSE
  )
}

#' Summarize scenario counts / frequencies over filtered pairs.
#'
#' Also returns most-frequent A–D code (ties → first in A…D) and the latest
#' successive pair's scenario (last row by Date_next / row order).
summarize_hfv_scenarios <- function(scenario_df, thr = NULL) {
  codes <- .HFV_SCENARIO_CODES
  abcd <- c("A", "B", "C", "D")
  thr_use <- if (is.null(thr)) {
    hfv_scenario_threshold_defaults()
  } else {
    utils::modifyList(hfv_scenario_threshold_defaults(), as.list(thr))
  }
  empty_counts <- setNames(as.integer(rep(0L, length(codes))), codes)
  empty <- list(
    n = 0L,
    counts = empty_counts,
    freq = setNames(rep(NA_real_, length(codes)), codes),
    most_frequent = NA_character_,
    most_frequent_n = 0L,
    latest = NA_character_,
    latest_date = as.Date(NA),
    latest_date_next = as.Date(NA),
    thresholds = thr_use,
    pairs = scenario_df
  )
  if (is.null(scenario_df) || !is.data.frame(scenario_df) || nrow(scenario_df) < 1) {
    return(empty)
  }
  sc <- as.character(scenario_df$scenario)
  sc[!sc %in% codes & !is.na(sc)] <- "other"
  sc[is.na(sc)] <- "other"
  n <- length(sc)
  counts <- empty_counts
  tab <- table(factor(sc, levels = codes))
  counts[codes] <- as.integer(tab[codes])
  freq <- if (n > 0L) {
    setNames(as.numeric(counts) / n, codes)
  } else {
    empty$freq
  }
  n_abcd <- as.integer(counts[abcd])
  most_frequent <- if (any(n_abcd > 0L)) abcd[which.max(n_abcd)] else NA_character_
  most_frequent_n <- if (!is.na(most_frequent)) {
    as.integer(counts[[most_frequent]])
  } else {
    0L
  }
  # Prefer chronological latest by Date_next when available
  ord <- seq_len(nrow(scenario_df))
  if ("Date_next" %in% names(scenario_df)) {
    dn <- suppressWarnings(as.Date(scenario_df$Date_next))
    if (any(is.finite(dn))) {
      ord <- order(dn, na.last = TRUE)
    }
  }
  last_i <- ord[length(ord)]
  latest <- as.character(sc[last_i])
  latest_date <- if ("Date" %in% names(scenario_df)) {
    suppressWarnings(as.Date(scenario_df$Date[last_i]))
  } else {
    as.Date(NA)
  }
  latest_date_next <- if ("Date_next" %in% names(scenario_df)) {
    suppressWarnings(as.Date(scenario_df$Date_next[last_i]))
  } else {
    as.Date(NA)
  }
  list(
    n = as.integer(n),
    counts = counts,
    freq = freq,
    most_frequent = most_frequent,
    most_frequent_n = most_frequent_n,
    latest = latest,
    latest_date = latest_date,
    latest_date_next = latest_date_next,
    thresholds = thr_use,
    pairs = scenario_df
  )
}

#' Aggregate historical FV vs market validation: frequencies + magnitude + OOS.
#'
#' @param from,to Date bounds on valuation date Date_t
#' @param as_of Only count pairs with Date_next <= as_of when oos_mode uses realized filter
#' @param oos_mode "realized" (default) = Date_next <= as_of;
#'   "insample" = no Date_next filter; "expanding" = also report expanding-window hit rate
#' @param thr Optional HFV scenario thresholds (from MOS Assumptions); defaults apply when NULL
summarize_fv_market_validation <- function(valuation_df, from = NULL, to = NULL,
                                           as_of = Sys.Date(),
                                           oos_mode = c("realized", "insample", "expanding"),
                                           locale = "zh-TW",
                                           thr = NULL) {
  oos_mode <- match.arg(oos_mode)
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    tryCatch(normalize_ui_locale(locale), error = function(e) "zh-TW")
  } else {
    as.character(locale %||% "zh-TW")[1]
  }
  en <- identical(loc, "en")
  thr_use <- if (is.null(thr)) {
    hfv_scenario_threshold_defaults()
  } else {
    utils::modifyList(hfv_scenario_threshold_defaults(), as.list(thr))
  }
  pairs <- build_fv_convergence_pairs(valuation_df)
  .empty_outlook <- list(
    mos_now = NA_real_, bucket = NA_character_, n = 0L,
    p_up = NA_real_, p_down = NA_real_,
    mean_ret = NA_real_, median_ret = NA_real_,
    mean_up = NA_real_, mean_down = NA_real_,
    small_sample = TRUE, note = if (en) "Insufficient data" else "資料不足"
  )
  empty <- list(
    pairs = pairs,
    n = 0L,
    n_above = 0L,
    n_below = 0L,
    n_flat_vs = 0L,
    p_above = NA_real_,
    p_below = NA_real_,
    p_flat_vs = NA_real_,
    n_toward = 0L,
    n_away = 0L,
    n_flat = 0L,
    p_toward = NA_real_,
    p_away = NA_real_,
    p_flat = NA_real_,
    n_up = 0L,
    n_down = 0L,
    n_flat_price = 0L,
    p_up = NA_real_,
    p_down = NA_real_,
    p_flat_price = NA_real_,
    mean_ret = NA_real_,
    median_ret = NA_real_,
    mean_gap = NA_real_,
    median_gap = NA_real_,
    mean_gap_above = NA_real_,
    median_gap_above = NA_real_,
    mean_gap_below = NA_real_,
    median_gap_below = NA_real_,
    mean_abs_gap = NA_real_,
    median_abs_gap = NA_real_,
    n_up_below = 0L,
    n_down_above = 0L,
    q12_diverge_n = 0L,
    oos_n = 0L,
    oos_hit_rate = NA_real_,
    oos_dir_n = 0L,
    oos_dir_hit_rate = NA_real_,
    oos_mode = oos_mode,
    from = from,
    to = to,
    as_of = as_of,
    small_sample = TRUE,
    note = if (en) "Insufficient data" else "資料不足",
    frame = if (en) "Historical Fundamental Validation: next-period price direction vs FV (not a strategy backtest)" else "歷史基本面驗證：市價下期漲跌與相對 FV（非策略回測）",
    fallbacks = summarize_hist_param_fallbacks(valuation_df, locale = loc),
    no_strategy_fv = FALSE,
    mos_stats = summarize_mos_next_period_stats(valuation_df),
    mos_outlook = .empty_outlook,
    direction_forecasts = build_hfv_direction_forecasts(NULL),
    direction_tip = tip_hfv_direction_forecast(NULL, locale = locale),
    scenarios = summarize_hfv_scenarios(NULL)
  )
  # 無復盤模型 FV → valuation 無有限 fair_value → 無配對
  n_fv <- if (!is.null(valuation_df) && is.data.frame(valuation_df) &&
             "fair_value" %in% names(valuation_df)) {
    sum(is.finite(valuation_df$fair_value) & valuation_df$fair_value > 0, na.rm = TRUE)
  } else {
    0L
  }
  if (nrow(pairs) < 1) {
    if (n_fv < 1L) {
      empty$no_strategy_fv <- TRUE
      empty$note <- if (en) {
        paste0(
          "No Replay Fair Value yet (no Replay model selected, or that model has no finite value). ",
          "Pick DCF / DDM / RI / P/B / NAV in Replay model, then validate; Replay uses that single model only and does not average."
        )
      } else {
        paste0(
          "目前無復盤理論 FV（未選擇復盤模型，或該模型無有限值）。",
          "請於「復盤模型」單選 DCF／DDM／RI／P/B／NAV 後再驗證；復盤結果僅依單選模型，不暗設平均。"
        )
      }
    }
    fc0 <- build_hfv_direction_forecasts(valuation_df)
    empty$direction_forecasts <- fc0
    empty$direction_tip <- tip_hfv_direction_forecast(fc0, locale = locale)
    empty$mos_outlook <- causal_mos_outlook_from_forecast(fc0, locale = locale)
    return(empty)
  }

  from <- if (is.null(from) || length(from) < 1 || is.na(from[1])) NULL else as.Date(from)[1]
  to <- if (is.null(to) || length(to) < 1 || is.na(to[1])) NULL else as.Date(to)[1]
  as_of <- if (is.null(as_of) || length(as_of) < 1 || is.na(as_of[1])) Sys.Date() else as.Date(as_of)[1]
  keep <- rep(TRUE, nrow(pairs))
  if (!is.null(from)) keep <- keep & pairs$Date >= from
  if (!is.null(to)) keep <- keep & pairs$Date <= to
  if (oos_mode %in% c("realized", "expanding")) {
    keep <- keep & !is.na(pairs$Date_next) & pairs$Date_next <= as_of
  }
  pp <- pairs[keep, , drop = FALSE]
  n <- nrow(pp)
  scenario_all <- build_hfv_scenario_pairs(valuation_df, thr = thr_use)
  sc_keep <- rep(TRUE, nrow(scenario_all))
  if (nrow(scenario_all) > 0L) {
    if (!is.null(from)) sc_keep <- sc_keep & scenario_all$Date >= from
    if (!is.null(to)) sc_keep <- sc_keep & scenario_all$Date <= to
    if (oos_mode %in% c("realized", "expanding")) {
      sc_keep <- sc_keep & !is.na(scenario_all$Date_next) & scenario_all$Date_next <= as_of
    }
  }
  scenarios <- summarize_hfv_scenarios(scenario_all[sc_keep, , drop = FALSE], thr = thr_use)
  if (n < 1) {
    empty$pairs <- pp
    empty$scenarios <- scenarios
    empty$note <- if (en) "No realized next-period pairs in the selected window" else "選定期間內無已實現下期配對"
    fc0 <- build_hfv_direction_forecasts(valuation_df)
    empty$direction_forecasts <- fc0
    empty$direction_tip <- tip_hfv_direction_forecast(fc0, locale = locale)
    empty$mos_outlook <- causal_mos_outlook_from_forecast(fc0, locale = locale)
    return(empty)
  }
  n_above <- sum(pp$vs_fv == "之上", na.rm = TRUE)
  n_below <- sum(pp$vs_fv == "之下", na.rm = TRUE)
  n_flat_vs <- sum(pp$vs_fv == "持平", na.rm = TRUE)
  n_toward <- sum(pp$outcome == "趨近", na.rm = TRUE)
  n_away <- sum(pp$outcome == "遠離", na.rm = TRUE)
  n_flat <- sum(pp$outcome == "持平", na.rm = TRUE)
  gaps <- as.numeric(pp$gap_next)
  gaps_ok <- gaps[is.finite(gaps)]
  above_g <- gaps[pp$vs_fv == "之上" & is.finite(gaps)]
  below_g <- gaps[pp$vs_fv == "之下" & is.finite(gaps)]

  rets <- as.numeric(pp$ret_next)
  rets_ok <- rets[is.finite(rets)]
  n_up <- sum(rets_ok > 0)
  n_down <- sum(rets_ok < 0)
  n_flat_price <- sum(rets_ok == 0)
  n_ret <- length(rets_ok)
  # Q1 vs Q2 can diverge on the same pair: price rose but still below FV_t,
  # or price fell but still above FV_t. These counts make the independence concrete.
  n_up_below <- sum(pp$dir_price == "漲" & pp$vs_fv == "之下", na.rm = TRUE)
  n_down_above <- sum(pp$dir_price == "跌" & pp$vs_fv == "之上", na.rm = TRUE)
  q12_diverge_n <- as.integer(n_up_below + n_down_above)

  # Expanding-window OOS: FV side + price direction (separate)
  oos_hit_rate <- NA_real_
  oos_n <- 0L
  oos_dir_hit_rate <- NA_real_
  oos_dir_n <- 0L
  if (identical(oos_mode, "expanding") && n >= 3L) {
    hits <- logical(0)
    dir_hits <- logical(0)
    for (i in seq_len(n)) {
      prior <- pp[pp$Date_next < pp$Date[i], , drop = FALSE]
      if (nrow(prior) < 2L) next
      p_ab <- mean(prior$vs_fv == "之上", na.rm = TRUE)
      pred <- if (is.finite(p_ab) && p_ab > 0.5) "之上" else if (is.finite(p_ab) && p_ab < 0.5) "之下" else NA_character_
      if (!is.na(pred)) hits <- c(hits, identical(pp$vs_fv[i], pred))

      p_up_prior <- mean(prior$dir_price == "漲", na.rm = TRUE)
      pred_dir <- if (is.finite(p_up_prior) && p_up_prior > 0.5) {
        "漲"
      } else if (is.finite(p_up_prior) && p_up_prior < 0.5) {
        "跌"
      } else {
        NA_character_
      }
      if (!is.na(pred_dir) && !is.na(pp$dir_price[i])) {
        dir_hits <- c(dir_hits, identical(pp$dir_price[i], pred_dir))
      }
    }
    oos_n <- length(hits)
    if (oos_n > 0L) oos_hit_rate <- mean(hits)
    oos_dir_n <- length(dir_hits)
    if (oos_dir_n > 0L) oos_dir_hit_rate <- mean(dir_hits)
  }

  # Full-sample MOS stats: descriptive only (may include later pairs) — not the tip forecast
  mos_stats <- summarize_mos_next_period_stats(valuation_df)

  # Expanding-window causal forecast: Replay FV × actual price → next actual P(up)/P(down)
  direction_forecasts <- build_hfv_direction_forecasts(valuation_df)
  if ((!is.null(from) || !is.null(to)) && nrow(direction_forecasts) > 0L) {
    keep_fc <- rep(TRUE, nrow(direction_forecasts))
    if (!is.null(from)) keep_fc <- keep_fc & direction_forecasts$Date >= from
    if (!is.null(to)) keep_fc <- keep_fc & direction_forecasts$Date <= to
    direction_forecasts_view <- direction_forecasts[keep_fc, , drop = FALSE]
  } else {
    direction_forecasts_view <- direction_forecasts
  }
  direction_tip <- tip_hfv_direction_forecast(direction_forecasts, locale = locale)
  # MOS outlook at tip must be causal (same expanding window) — never full-sample backfill
  mos_outlook <- causal_mos_outlook_from_forecast(direction_forecasts, locale = locale)

  small <- n < 5L
  note <- if (small) {
    sprintf(
      if (en) {
        "Sample n=%d < 5; treat as indicative only (Yahoo annual depth is limited; restated statements still carry look-ahead risk). Tip odds use causal priors with Date_next ≤ tip only — no future backfill."
      } else {
        "樣本 n=%d＜5，僅供參考（Yahoo 年報深度有限；重編財報仍有 look-ahead 風險）。可衡量時刻機率僅用 Date下一期≤tip 的因果先驗，不以未來回推。"
      },
      n
    )
  } else {
    sprintf(
      if (en) {
        "Sample n=%d: expanding-window causal Replay FV × historical actual price (MOS) for tip next actual-price odds (Date_next ≤ tip; no future backfill); also reports whether price moved toward / away from FV (not a trading-strategy backtest; not a forecast guarantee)."
      } else {
        "樣本 n=%d：以復盤估值×歷史實際股價（MOS）之擴張窗因果關係，預測可衡量時刻下期實際市價漲跌機率（Date下一期≤tip；禁止未來資料回推）；另報告相對 FV 縮小／擴大（非交易策略回測；非預測保證）。"
      },
      n
    )
  }
  list(
    pairs = pp,
    n = as.integer(n),
    n_above = as.integer(n_above),
    n_below = as.integer(n_below),
    n_flat_vs = as.integer(n_flat_vs),
    p_above = n_above / n,
    p_below = n_below / n,
    p_flat_vs = n_flat_vs / n,
    n_toward = as.integer(n_toward),
    n_away = as.integer(n_away),
    n_flat = as.integer(n_flat),
    p_toward = n_toward / n,
    p_away = n_away / n,
    p_flat = n_flat / n,
    n_up = as.integer(n_up),
    n_down = as.integer(n_down),
    n_flat_price = as.integer(n_flat_price),
    p_up = if (n_ret > 0L) n_up / n_ret else NA_real_,
    p_down = if (n_ret > 0L) n_down / n_ret else NA_real_,
    p_flat_price = if (n_ret > 0L) n_flat_price / n_ret else NA_real_,
    mean_ret = if (n_ret > 0L) mean(rets_ok) else NA_real_,
    median_ret = if (n_ret > 0L) stats::median(rets_ok) else NA_real_,
    mean_gap = if (length(gaps_ok)) mean(gaps_ok) else NA_real_,
    median_gap = if (length(gaps_ok)) stats::median(gaps_ok) else NA_real_,
    mean_gap_above = if (length(above_g)) mean(above_g) else NA_real_,
    median_gap_above = if (length(above_g)) stats::median(above_g) else NA_real_,
    mean_gap_below = if (length(below_g)) mean(below_g) else NA_real_,
    median_gap_below = if (length(below_g)) stats::median(below_g) else NA_real_,
    mean_abs_gap = if (length(gaps_ok)) mean(abs(gaps_ok)) else NA_real_,
    median_abs_gap = if (length(gaps_ok)) stats::median(abs(gaps_ok)) else NA_real_,
    n_up_below = as.integer(n_up_below),
    n_down_above = as.integer(n_down_above),
    q12_diverge_n = q12_diverge_n,
    oos_n = as.integer(oos_n),
    oos_hit_rate = oos_hit_rate,
    oos_dir_n = as.integer(oos_dir_n),
    oos_dir_hit_rate = oos_dir_hit_rate,
    oos_mode = oos_mode,
    from = from,
    to = to,
    as_of = as_of,
    small_sample = small,
    note = note,
    frame = if (en) "Historical Fundamental Validation: next-period price direction vs FV (not a strategy backtest)" else "歷史基本面驗證：市價下期漲跌與相對 FV（非策略回測）",
    fallbacks = summarize_hist_param_fallbacks(valuation_df, locale = loc),
    no_strategy_fv = FALSE,
    mos_stats = mos_stats,
    mos_outlook = mos_outlook,
    direction_forecasts = direction_forecasts_view,
    direction_tip = direction_tip,
    scenarios = scenarios
  )
}

#' @rdname summarize_fv_market_validation
#' @export
summarize_fv_convergence <- function(valuation_df, from = NULL, to = NULL,
                                     as_of = Sys.Date(),
                                     oos_mode = c("realized", "insample", "expanding"),
                                     locale = "zh-TW") {
  summarize_fv_market_validation(
    valuation_df, from = from, to = to, as_of = as_of, oos_mode = oos_mode,
    locale = locale
  )
}

#' Static Live vs Hist parameter inventory for Backtest UI (US-first).
pit_param_inventory_table <- function(locale = "zh-TW") {
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    tryCatch(normalize_ui_locale(locale), error = function(e) "zh-TW")
  } else {
    as.character(locale %||% "zh-TW")[1]
  }
  df <- data.frame(
    模型 = c(
      "共用", "共用", "共用", "共用", "共用", "共用", "共用",
      "DCF", "DCF", "DCF", "DCF", "DCF",
      "DDM", "DDM",
      "RI", "RI", "RI",
      "P/B", "P/B"
    ),
    參數 = c(
      "Price", "IS/BS/CF 年欄", "Rf", "β", "Rm", "We/Wd", "Shares",
      "FCF0", "g / SGR", "WACC / Ke", "Rd / Tax", "NOPAT·CapEx·ΔNWC 全表",
      "DPS", "g / Ke",
      "BVPS", "ROE / payout", "g / Ke",
      "BVPS", "Target P/B"
    ),
    Live來源 = c(
      "Yahoo quote", "Yahoo scrape", "US:^TNX；TW:session/fallback", "Summary／產業／手動", "產業 rm_avg／UI", "市值結構", "BS＋報價對齊",
      "FCF 預測表", "永續 g 方法／UI", "CAPM→WACC", "Interest/Debt；稅率 UI", "fcf_projection_module",
      "CF 股利÷股數", "中央 Ke／SGR",
      "Equity÷股數", "NI/Equity；UI fade", "中央 g／Ke",
      "Equity÷股數", "Justified＋產業＋歷史"
    ),
    Hist_PIT來源 = c(
      "fetch_price_history_df", "build_annual_fundamentals", "US:^TNX；TW:session Rf（無台債序列）", "estimate_rolling_beta", "trailing realized bench（US:SPY／TW:0050）", "當日價×PIT shares/debt", "年欄股數（ADR 倍率固定）",
      "CF Free Cash Flow 列；優先 NOPAT/D&A/CapEx/ΔNWC 邊際×營收", "截至該年營收／NI／FCF 成長（clamp＜r）", "Rolling β＋Rf＋Rm＋PIT We/Wd", "Interest/Debt；Tax/Pretax（缺則 session／法定稅）", "有邊際則 .dcf_unit_fcff_path；否則幾何 FCF",
      "dividends_paid÷shares", "PIT Ke；g 同上",
      "equity_book÷shares", "當期 ROE／payout", "PIT Ke；g 同上",
      "equity_book÷shares", "Justified (ROE−g)/(Ke−g)"
    ),
    狀態 = c(
      "PIT", "PIT（約 4 FY；period_end+90d）", "PIT", "PIT", "PIT（非 Damodaran ERP）", "PIT", "Partial",
      "PIT", "PIT（推估）", "PIT", "PIT（有資料時）", "PIT 邊際近似／Fallback",
      "PIT", "PIT",
      "PIT", "PIT", "PIT",
      "PIT", "PIT（Justified）"
    ),
    stringsAsFactors = FALSE
  )
  if (!identical(loc, "en")) return(df)
  df$模型[df$模型 == "共用"] <- "Shared"
  names(df) <- c("Model", "Parameter", "Live source", "Hist PIT source", "Status")
  en_map <- c(
    "IS/BS/CF 年欄" = "IS/BS/CF year columns",
    "NOPAT·CapEx·ΔNWC 全表" = "NOPAT · CapEx · ΔNWC full table",
    "US:^TNX；TW:session/fallback" = "US: ^TNX; TW: session/fallback",
    "Summary／產業／手動" = "Summary / industry / manual",
    "產業 rm_avg／UI" = "Industry rm_avg / UI",
    "市值結構" = "Market-cap structure",
    "BS＋報價對齊" = "BS + quote alignment",
    "FCF 預測表" = "FCF projection table",
    "永續 g 方法／UI" = "Perpetual g method / UI",
    "Interest/Debt；稅率 UI" = "Interest/Debt; tax-rate UI",
    "CF 股利÷股數" = "CF dividends / shares",
    "中央 Ke／SGR" = "Central Ke / SGR",
    "Equity÷股數" = "Equity / shares",
    "Justified＋產業＋歷史" = "Justified + industry + history",
    "US:^TNX；TW:session Rf（無台債序列）" = "US: ^TNX; TW: session Rf (no TW bond series)",
    "trailing realized bench（US:SPY／TW:0050）" = "trailing realized bench (US: SPY / TW: 0050)",
    "當日價×PIT shares/debt" = "That-day price × PIT shares/debt",
    "年欄股數（ADR 倍率固定）" = "Year-column shares (ADR ratio held fixed)",
    "CF Free Cash Flow 列；優先 NOPAT/D&A/CapEx/ΔNWC 邊際×營收" = "CF Free Cash Flow row; prefer NOPAT/D&A/CapEx/ΔNWC margins × Revenue",
    "截至該年營收／NI／FCF 成長（clamp＜r）" = "Revenue / NI / FCF growth through that year (clamp < r)",
    "Rolling β＋Rf＋Rm＋PIT We/Wd" = "Rolling β + Rf + Rm + PIT We/Wd",
    "Interest/Debt；Tax/Pretax（缺則 session／法定稅）" = "Interest/Debt; Tax/Pretax (else session / statutory tax)",
    "有邊際則 .dcf_unit_fcff_path；否則幾何 FCF" = "If margins exist, .dcf_unit_fcff_path; else geometric FCF",
    "dividends_paid÷shares" = "dividends_paid / shares",
    "PIT Ke；g 同上" = "PIT Ke; g as above",
    "equity_book÷shares" = "equity_book / shares",
    "當期 ROE／payout" = "Current ROE / payout",
    "PIT（約 4 FY；period_end+90d）" = "PIT (~4 FY; period_end+90d)",
    "PIT（非 Damodaran ERP）" = "PIT (not Damodaran ERP)",
    "PIT（推估）" = "PIT (estimated)",
    "PIT（有資料時）" = "PIT (when data exist)",
    "PIT 邊際近似／Fallback" = "PIT margin approximation / Fallback",
    "PIT（Justified）" = "PIT (Justified)"
  )
  for (col in c("Parameter", "Live source", "Hist PIT source", "Status")) {
    vals <- as.character(df[[col]])
    hit <- vals %in% names(en_map)
    vals[hit] <- unname(en_map[vals[hit]])
    df[[col]] <- vals
  }
  df
}

