# ==========================================
# statement_industry_inference.R
# 從三大報表結構啟發式推知產業鍵候選／產品性質標籤
#
# - 工程門檻，非學術標準、非 ticker 特例。
# - 僅建議 industry_standards 鍵；禁止估值公式分支／靜默覆寫 industry_choice。
# - 與財報屬性（fundamental_profile.R）互補：屬性＝重視什麼；本檔＝可套用的產業鍵候選。
# ==========================================

.STMT_IND_THRESH <- list(
  rd_rev_high = 0.08,
  rd_rev_soft = 0.04,
  gpm_high = 40,
  gpm_saas = 55,
  capex_rev_high = 0.12,
  capex_rev_mid = 0.08,
  capex_rev_low = 0.04,
  inv_assets_high = 0.15,
  inv_assets_soft = 0.08,
  intang_assets_high = 0.20,
  deferred_assets_min = 0.02,
  asset_turnover_low = 0.55,
  asset_turnover_fin = 0.35,
  lev_fin = 0.35,
  rev_to_eq_shell = 0.20
)

#' Resolve a stmt_ind_* UI string for the given locale (never rely on ui_str default en).
.stmt_ind_ui_str <- function(key, locale = "zh-TW", fallback_en = "", fallback_zh = "") {
  loc <- as.character(locale %||% "zh-TW")[1]
  en <- identical(loc, "en") || identical(loc, "en-US")
  if (exists("ui_str", mode = "function")) {
    s <- tryCatch(ui_str(key, locale = loc), error = function(e) "")
    if (nzchar(as.character(s %||% "")[1]) && !identical(s, key)) {
      return(as.character(s)[1])
    }
  }
  if (en) {
    as.character(fallback_en %||% key)[1]
  } else {
    as.character(fallback_zh %||% fallback_en %||% key)[1]
  }
}

#' Product-nature tag → display label (prefer ui_locale)
.stmt_ind_product_tag_label <- function(tag, locale = "zh-TW") {
  id <- as.character(tag %||% "")[1]
  loc <- as.character(locale %||% "zh-TW")[1]
  .stmt_ind_ui_str(
    paste0("stmt_ind_tag_", id), locale = loc,
    fallback_en = c(
      subscription_like = "Subscription / deferred-revenue lean",
      rd_intensive = "R&D-intensive",
      inventory_heavy = "Inventory-heavy",
      capex_heavy = "CapEx-heavy",
      intangibles_heavy = "Intangibles-heavy",
      financial_book_like = "Financial / book-leaning",
      holding_shell = "Holding / asset shell"
    )[[id]] %||% id,
    fallback_zh = c(
      subscription_like = "訂閱／遞延收入取向",
      rd_intensive = "研發密集",
      inventory_heavy = "庫存密集",
      capex_heavy = "資本支出密集",
      intangibles_heavy = "無形資產偏高",
      financial_book_like = "金融／帳面取向",
      holding_shell = "控股／資產殼"
    )[[id]] %||% id
  )
}

#' How this product tag was judged (quantitative IS/BS/CF only)
.stmt_ind_product_tag_how <- function(tag, locale = "zh-TW", signals = NULL) {
  id <- as.character(tag %||% "")[1]
  loc <- as.character(locale %||% "zh-TW")[1]
  base <- .stmt_ind_ui_str(
    paste0("stmt_ind_tag_how_", id), locale = loc,
    fallback_en = c(
      subscription_like = "Deferred Revenue/Assets ≥ 2% + GPM ≥ 55% + CapEx/Rev ≤ 4%",
      rd_intensive = "R&D/Revenue ≥ 4% (stronger ≥ 8%)",
      inventory_heavy = "Inventory/Assets ≥ 8% (stronger ≥ 15%)",
      capex_heavy = "CapEx/Revenue ≥ 8% (stronger ≥ 12%)",
      intangibles_heavy = "Intangibles+Goodwill/Assets ≥ 20%",
      financial_book_like = "Asset turnover < 0.35 + Debt/Assets ≥ 35%",
      holding_shell = "Revenue/Equity < 0.20 + FCF not positive"
    )[[id]] %||% "",
    fallback_zh = c(
      subscription_like = "遞延收入／Assets ≥ 2%＋GPM ≥ 55%＋CapEx／營收 ≤ 4%",
      rd_intensive = "R&D／營收 ≥ 4%（強訊號 ≥ 8%）",
      inventory_heavy = "Inventory／Assets ≥ 8%（強訊號 ≥ 15%）",
      capex_heavy = "CapEx／營收 ≥ 8%（強訊號 ≥ 12%）",
      intangibles_heavy = "Intangibles＋Goodwill／Assets ≥ 20%",
      financial_book_like = "Asset turnover < 0.35＋Debt／Assets ≥ 35%",
      holding_shell = "Revenue／Equity < 0.20＋FCF 非正"
    )[[id]] %||% ""
  )
  # Append live ratios when finite (keeps annotation concrete).
  sig <- signals
  fmt_pct <- function(x, digits = 0) {
    v <- suppressWarnings(as.numeric(x)[1])
    if (!is.finite(v)) return(NA_character_)
    paste0(format(round(100 * v, digits), nsmall = digits), "%")
  }
  fmt_num <- function(x, digits = 1) {
    v <- suppressWarnings(as.numeric(x)[1])
    if (!is.finite(v)) return(NA_character_)
    format(round(v, digits), nsmall = digits)
  }
  live <- switch(
    id,
    subscription_like = {
      parts <- c(
        if (!is.null(sig$deferred_assets)) paste0("DefRev/A=", fmt_pct(sig$deferred_assets, 1)),
        if (!is.null(sig$gpm)) paste0("GPM=", fmt_num(sig$gpm, 0), "%"),
        if (!is.null(sig$capex_rev)) paste0("CapEx/Rev=", fmt_pct(sig$capex_rev, 1))
      )
      paste(parts[!is.na(parts)], collapse = " · ")
    },
    rd_intensive = {
      p <- if (!is.null(sig$rd_rev)) paste0("R&D/Rev=", fmt_pct(sig$rd_rev, 1)) else NA_character_
      if (is.na(p)) "" else p
    },
    inventory_heavy = {
      p <- if (!is.null(sig$inv_assets)) paste0("Inv/A=", fmt_pct(sig$inv_assets, 1)) else NA_character_
      if (is.na(p)) "" else p
    },
    capex_heavy = {
      parts <- c(
        if (!is.null(sig$capex_rev)) paste0("CapEx/Rev=", fmt_pct(sig$capex_rev, 1)),
        if (!is.null(sig$asset_turnover)) paste0("AT=", fmt_num(sig$asset_turnover, 2))
      )
      paste(parts[!is.na(parts)], collapse = " · ")
    },
    intangibles_heavy = {
      p <- if (!is.null(sig$intang_assets)) paste0("Intang/A=", fmt_pct(sig$intang_assets, 1)) else NA_character_
      if (is.na(p)) "" else p
    },
    financial_book_like = {
      parts <- c(
        if (!is.null(sig$asset_turnover)) paste0("AT=", fmt_num(sig$asset_turnover, 2)),
        if (!is.null(sig$debt_to_assets)) paste0("D/A=", fmt_pct(sig$debt_to_assets, 0))
      )
      paste(parts[!is.na(parts)], collapse = " · ")
    },
    holding_shell = {
      parts <- c(
        if (!is.null(sig$rev_to_eq)) paste0("Rev/Eq=", fmt_num(sig$rev_to_eq, 2)),
        if (!is.null(sig$fcf_pos)) paste0("FCF+", if (isTRUE(sig$fcf_pos)) "Y" else "N")
      )
      paste(parts[!is.na(parts)], collapse = " · ")
    },
    ""
  )
  if (nzchar(as.character(live %||% "")[1])) {
    paste0(base, " · ", live)
  } else {
    base
  }
}

#' @return numeric or NA
.stmt_ind_num <- function(x) {
  suppressWarnings(as.numeric(x)[1])
}

#' Safe current / average extractors (tolerate missing helpers in unit tests).
.stmt_ind_metric_avg <- function(df, pattern, include_ttm = FALSE) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(NA_real_)
  row <- tryCatch(
    select_clean_metric_row(df, pattern, include_ttm = include_ttm),
    error = function(e) NULL
  )
  if (is.null(row)) return(NA_real_)
  tryCatch(get_avg(row), error = function(e) NA_real_)
}

.stmt_ind_metric_now <- function(df, pattern, kind = "stock") {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(NA_real_)
  tryCatch(
    select_current_metric(df, pattern, kind),
    error = function(e) NA_real_
  )
}

#' Infer industry_standards key candidates + product-nature tags from statements.
#'
#' @param d_cf cash-flow statement
#' @param d_is income statement
#' @param d_bs balance sheet
#' @param current_key currently selected industry_choice (for conflict flag)
#' @param max_n max candidates to return
#' @return list(candidates, product_tags, confidence, signals, conflicts_with)
infer_industry_candidates_from_statements <- function(d_cf = NULL,
                                                     d_is = NULL,
                                                     d_bs = NULL,
                                                     current_key = "",
                                                     max_n = 3L) {
  empty <- list(
    candidates = data.frame(
      industry_key = character(0),
      score = numeric(0),
      reason_en = character(0),
      reason_zh = character(0),
      stringsAsFactors = FALSE
    ),
    product_tags = character(0),
    confidence = "low",
    signals = list(),
    conflicts_with = ""
  )

  has_is <- !is.null(d_is) && is.data.frame(d_is) && nrow(d_is) > 0
  has_bs <- !is.null(d_bs) && is.data.frame(d_bs) && nrow(d_bs) > 0
  has_cf <- !is.null(d_cf) && is.data.frame(d_cf) && nrow(d_cf) > 0
  if (!isTRUE(has_is) && !isTRUE(has_bs)) return(empty)

  thr <- .STMT_IND_THRESH

  rev <- if (isTRUE(has_is)) {
    .stmt_ind_metric_avg(d_is, "Total Revenue", include_ttm = FALSE)
  } else {
    NA_real_
  }
  if (!is.finite(rev) || rev <= 0) {
    rev_now <- if (isTRUE(has_is)) {
      .stmt_ind_metric_now(d_is, "^Total Revenue$", "flow")
    } else {
      NA_real_
    }
    if (is.finite(rev_now) && rev_now > 0) rev <- rev_now
  }

  gp <- if (isTRUE(has_is)) {
    .stmt_ind_metric_avg(d_is, "Gross Profit", include_ttm = FALSE)
  } else {
    NA_real_
  }
  gpm <- if (is.finite(gp) && is.finite(rev) && rev != 0) gp / rev * 100 else NA_real_

  rd <- if (isTRUE(has_is)) {
    abs(.stmt_ind_metric_avg(
      d_is, "Research And Development|Research & Development", include_ttm = FALSE
    ))
  } else {
    NA_real_
  }
  if (!is.finite(rd) || rd <= 0) {
    rd <- if (isTRUE(has_is)) {
      abs(.stmt_ind_metric_now(
        d_is, "Research And Development|Research & Development", "flow"
      ))
    } else {
      NA_real_
    }
  }
  rd_rev <- if (is.finite(rd) && is.finite(rev) && rev > 0) rd / rev else NA_real_

  capex <- if (isTRUE(has_cf)) {
    abs(.stmt_ind_metric_avg(d_cf, "Capital Expenditure", include_ttm = FALSE))
  } else {
    NA_real_
  }
  if (!is.finite(capex) || capex <= 0) {
    capex <- if (isTRUE(has_cf)) {
      abs(.stmt_ind_metric_now(d_cf, "Capital Expenditure|Capital Expenditures", "flow"))
    } else {
      NA_real_
    }
  }
  capex_rev <- if (is.finite(capex) && is.finite(rev) && rev > 0) capex / rev else NA_real_

  assets <- if (isTRUE(has_bs)) {
    .stmt_ind_metric_avg(d_bs, "^Total Assets$", include_ttm = FALSE)
  } else {
    NA_real_
  }
  if (!is.finite(assets) || assets <= 0) {
    assets <- if (isTRUE(has_bs)) {
      .stmt_ind_metric_now(d_bs, "^Total Assets$", "stock")
    } else {
      NA_real_
    }
  }

  inventory <- if (isTRUE(has_bs)) {
    .stmt_ind_metric_now(d_bs, "^Inventory$", "stock")
  } else {
    NA_real_
  }
  inv_assets <- if (is.finite(inventory) && is.finite(assets) && assets > 0) {
    inventory / assets
  } else {
    NA_real_
  }

  intang <- if (isTRUE(has_bs)) {
    .stmt_ind_metric_now(
      d_bs,
      "Goodwill And Other Intangible Assets|Other Intangible Assets|^Goodwill$",
      "stock"
    )
  } else {
    NA_real_
  }
  intang_assets <- if (is.finite(intang) && is.finite(assets) && assets > 0) {
    intang / assets
  } else {
    NA_real_
  }

  deferred <- if (isTRUE(has_bs)) {
    v1 <- .stmt_ind_metric_now(
      d_bs, "^Current Deferred Revenue$|^Deferred Revenue$|Unearned Revenue", "stock"
    )
    v2 <- .stmt_ind_metric_now(d_bs, "Contract Liabilit", "stock")
    vals <- c(v1, v2)
    vals <- vals[is.finite(vals) & vals > 0]
    if (length(vals)) max(vals) else NA_real_
  } else {
    NA_real_
  }
  deferred_assets <- if (is.finite(deferred) && is.finite(assets) && assets > 0) {
    deferred / assets
  } else {
    NA_real_
  }

  debt <- if (isTRUE(has_bs)) {
    .stmt_ind_metric_avg(d_bs, "^Total Debt$", include_ttm = FALSE)
  } else {
    NA_real_
  }
  if (!is.finite(debt)) {
    debt <- if (isTRUE(has_bs)) .stmt_ind_metric_now(d_bs, "^Total Debt$|Long Term Debt", "stock") else NA_real_
  }
  lev <- if (is.finite(debt) && is.finite(assets) && assets > 0) debt / assets else NA_real_

  equity <- if (isTRUE(has_bs) && exists("select_clean_metric_row_any", mode = "function") &&
                exists("EQUITY_PATTERNS", inherits = TRUE)) {
    tryCatch(
      get_avg(select_clean_metric_row_any(d_bs, EQUITY_PATTERNS, include_ttm = FALSE)),
      error = function(e) NA_real_
    )
  } else if (isTRUE(has_bs)) {
    .stmt_ind_metric_now(d_bs, "Stockholders Equity|Common Stock Equity|Total Equity", "stock")
  } else {
    NA_real_
  }
  asset_turnover <- if (is.finite(rev) && is.finite(assets) && assets > 0) rev / assets else NA_real_
  rev_to_eq <- if (is.finite(rev) && is.finite(equity) && equity > 0) rev / equity else NA_real_

  fcf_pos <- FALSE
  if (isTRUE(has_cf)) {
    fcf_seq <- tryCatch(
      select_clean_metric_row(d_cf, "Free Cash Flow", include_ttm = FALSE),
      error = function(e) NULL
    )
    fcf_vals <- suppressWarnings(as.numeric(na.omit(fcf_seq)))
    fcf_pos <- length(fcf_vals) > 0 && isTRUE(mean(fcf_vals, na.rm = TRUE) > 0)
  }

  signals <- list(
    rev = rev, gpm = gpm, rd_rev = rd_rev, capex_rev = capex_rev,
    inv_assets = inv_assets, intang_assets = intang_assets,
    deferred_assets = deferred_assets, asset_turnover = asset_turnover,
    debt_to_assets = lev, rev_to_eq = rev_to_eq, fcf_pos = fcf_pos
  )

  score_map <- list()
  reason_en <- list()
  reason_zh <- list()
  tags <- character(0)

  .bump <- function(key, pts, en, zh) {
    key <- as.character(key)[1]
    if (!nzchar(key)) return(invisible(NULL))
    if (exists("industry_standards", inherits = TRUE) &&
        is.list(industry_standards) &&
        !(key %in% names(industry_standards))) {
      return(invisible(NULL))
    }
    prev <- score_map[[key]] %||% 0
    score_map[[key]] <<- prev + as.numeric(pts)[1]
    if (is.null(reason_en[[key]]) || !nzchar(reason_en[[key]])) {
      reason_en[[key]] <<- as.character(en)[1]
      reason_zh[[key]] <<- as.character(zh)[1]
    }
    invisible(NULL)
  }

  # --- Subscription / SaaS-like ---
  if (is.finite(deferred_assets) && deferred_assets >= thr$deferred_assets_min &&
      is.finite(gpm) && gpm >= thr$gpm_saas &&
      (is.na(capex_rev) || capex_rev <= thr$capex_rev_low)) {
    tags <- c(tags, "subscription_like")
    .bump(
      "saas.SaaS_Cloud", 3.5,
      "Deferred revenue + high GPM + low CapEx/Revenue (subscription-like).",
      "遞延收入佔比、高毛利且 CapEx／營收偏低（訂閱取向）。"
    )
  }

  # --- R&D intensive ---
  if (is.finite(rd_rev) && rd_rev >= thr$rd_rev_soft) {
    tags <- c(tags, "rd_intensive")
    soft_capex <- is.na(capex_rev) || capex_rev <= thr$capex_rev_mid
    high_gpm <- is.finite(gpm) && gpm >= thr$gpm_high
    if (rd_rev >= thr$rd_rev_high && isTRUE(soft_capex) && isTRUE(high_gpm)) {
      .bump(
        "tech.Software", 3,
        "High R&D/Revenue with high GPM and contained CapEx.",
        "高研發／營收、高毛利且 CapEx 受控。"
      )
      .bump(
        "sc.IC_Design", 2.2,
        "High R&D intensity with asset-light CapEx profile (fabless-like).",
        "高研發密集且 CapEx 偏輕（Fabless 取向）。"
      )
      if (rd_rev >= 0.15) {
        .bump(
          "hc.Biotech", 1.5,
          "Very high R&D/Revenue (biotech-like intensity).",
          "研發／營收極高（生技取向）。"
        )
      }
    } else if (rd_rev >= thr$rd_rev_high) {
      .bump(
        "tech.Software", 1.8,
        "Elevated R&D/Revenue.",
        "研發／營收偏高。"
      )
      .bump(
        "hc.Pharma", 1.2,
        "Elevated R&D/Revenue (pharma-like).",
        "研發／營收偏高（製藥取向）。"
      )
    }
  }

  # --- CapEx heavy ---
  if (is.finite(capex_rev) && capex_rev >= thr$capex_rev_mid) {
    tags <- c(tags, "capex_heavy")
    low_to <- is.finite(asset_turnover) && asset_turnover < thr$asset_turnover_low
    pts <- if (capex_rev >= thr$capex_rev_high) 3 else 2
    if (isTRUE(low_to)) pts <- pts + 0.8
    .bump(
      "en.Utilities", pts,
      "High CapEx/Revenue with low asset turnover (utilities-like).",
      "高 CapEx／營收且資產週轉偏低（公用事業取向）。"
    )
    .bump(
      "sc.Foundry", pts - 0.3,
      "High CapEx intensity (foundry / fab-like).",
      "高 CapEx 密集（晶圓代工／Fab 取向）。"
    )
    .bump(
      "ind.Machinery", pts - 0.5,
      "High CapEx/Revenue (industrial machinery-like).",
      "高 CapEx／營收（機械設備取向）。"
    )
  }

  # --- Inventory heavy ---
  if (is.finite(inv_assets) && inv_assets >= thr$inv_assets_soft) {
    tags <- c(tags, "inventory_heavy")
    pts <- if (inv_assets >= thr$inv_assets_high) 3 else 1.8
    .bump(
      "retail.Brick_Mortar", pts,
      "Elevated inventory/assets (retail-like).",
      "存貨／資產偏高（實體零售取向）。"
    )
    .bump(
      "tech.Hardware", pts - 0.4,
      "Elevated inventory/assets (hardware-like).",
      "存貨／資產偏高（消費電子硬體取向）。"
    )
    .bump(
      "ec.Hardware", pts - 0.6,
      "Elevated inventory/assets (components-like).",
      "存貨／資產偏高（電子零組件取向）。"
    )
  }

  # --- Intangibles ---
  if (is.finite(intang_assets) && intang_assets >= thr$intang_assets_high) {
    tags <- c(tags, "intangibles_heavy")
    .bump(
      "tech.Software", 1.2,
      "High intangibles/assets.",
      "無形資產／總資產偏高。"
    )
    .bump(
      "hc.Pharma", 1.0,
      "High intangibles/assets (pharma-like).",
      "無形資產／總資產偏高（製藥取向）。"
    )
  }

  # --- Financial / book ---
  if (is.finite(asset_turnover) && asset_turnover < thr$asset_turnover_fin &&
      is.finite(lev) && lev >= thr$lev_fin) {
    tags <- c(tags, "financial_book_like")
    .bump(
      "fn.Banking", 3.2,
      "Low asset turnover with high leverage (financial / book-driven).",
      "低資產週轉且高槓桿（金融／帳面取向）。"
    )
    .bump(
      "fn.Insurance", 1.5,
      "Low turnover + leverage (insurance-like balance sheet).",
      "低週轉＋槓桿（保險取向資產負債）。"
    )
  }

  # --- Holding shell ---
  if (is.finite(rev_to_eq) && rev_to_eq < thr$rev_to_eq_shell && !isTRUE(fcf_pos)) {
    tags <- c(tags, "holding_shell")
    .bump(
      "fn.Conglomerate_Holding", 3.5,
      "Revenue small vs equity and FCF not positive (holding / asset shell).",
      "營收相對淨值很低且 FCF 非正（控股／資產殼）。"
    )
  }

  # --- Asset-light high margin without strong R&D (software / platforms soft) ---
  if (is.finite(gpm) && gpm >= thr$gpm_saas &&
      (is.na(capex_rev) || capex_rev <= thr$capex_rev_low) &&
      (is.na(rd_rev) || rd_rev < thr$rd_rev_soft) &&
      (is.na(inv_assets) || inv_assets < thr$inv_assets_soft)) {
    .bump(
      "tech.Internet_Platform", 1.4,
      "Very high GPM with low CapEx and low inventory (platform-like).",
      "極高毛利、低 CapEx 且庫存低（網路平台取向）。"
    )
    .bump(
      "tech.Software", 1.2,
      "Very high GPM with low CapEx (software-like).",
      "極高毛利且低 CapEx（軟體取向）。"
    )
  }

  tags <- unique(as.character(tags))
  keys <- names(score_map)
  if (!length(keys)) return(empty)

  scores <- vapply(keys, function(k) as.numeric(score_map[[k]]), numeric(1))
  ord <- order(scores, decreasing = TRUE)
  keys <- keys[ord]
  scores <- scores[ord]
  max_n <- max(1L, as.integer(max_n)[1])
  keep <- seq_len(min(max_n, length(keys)))
  keys <- keys[keep]
  scores <- scores[keep]

  cur <- trimws(as.character(current_key %||% "")[1])
  conflicts <- ""
  if (nzchar(cur) && !(cur %in% keys) && scores[1] >= 2.5) {
    conflicts <- cur
  }

  conf <- if (scores[1] >= 3.2 && length(tags) >= 1L) "medium" else "low"

  list(
    candidates = data.frame(
      industry_key = keys,
      score = as.numeric(scores),
      reason_en = vapply(keys, function(k) as.character(reason_en[[k]] %||% "")[1], character(1)),
      reason_zh = vapply(keys, function(k) as.character(reason_zh[[k]] %||% "")[1], character(1)),
      stringsAsFactors = FALSE
    ),
    product_tags = tags,
    confidence = conf,
    signals = signals,
    conflicts_with = conflicts
  )
}

#' Dashboard UI fragment for statement-inferred industry candidates.
#' Shows concise quantitative 註解 under each chip/tag (how the signal was judged).
#' @param inference list from infer_industry_candidates_from_statements
#' @param locale en / zh-TW
#' @param current_key selected industry_choice
stmt_industry_inference_ui <- function(inference,
                                       locale = "zh-TW",
                                       current_key = "") {
  if (is.null(inference) || !is.list(inference)) return(NULL)
  cand <- inference$candidates
  if (is.null(cand) || !is.data.frame(cand) || !nrow(cand)) return(NULL)

  loc <- as.character(locale %||% "zh-TW")[1]
  en <- identical(loc, "en") || identical(loc, "en-US")
  cur <- trimws(as.character(current_key %||% "")[1])
  sig <- inference$signals

  title <- .stmt_ind_ui_str(
    "stmt_ind_hint_title", locale = loc,
    fallback_en = "From statements (heuristic)",
    fallback_zh = "財報推知（啟發式）"
  )
  apply_lab <- .stmt_ind_ui_str(
    "stmt_ind_apply", locale = loc,
    fallback_en = "Apply",
    fallback_zh = "套用"
  )
  how_legend <- .stmt_ind_ui_str(
    "stmt_ind_how_legend", locale = loc,
    fallback_en = "Judged from IS/BS/CF ratios only (engineering thresholds).",
    fallback_zh = "僅依 IS／BS／CF 比率判斷（工程啟發式門檻）。"
  )

  conf <- as.character(inference$confidence %||% "low")[1]
  conf_lab <- .stmt_ind_ui_str(
    paste0("stmt_ind_conf_", conf), locale = loc,
    fallback_en = paste0("confidence: ", conf),
    fallback_zh = paste0(
      "信心：",
      if (identical(conf, "medium")) "中" else if (identical(conf, "low")) "低" else conf
    )
  )

  match_note <- NULL
  if (nzchar(cur) && cur %in% cand$industry_key) {
    match_txt <- .stmt_ind_ui_str(
      "stmt_ind_matches_current", locale = loc,
      fallback_en = "Aligned with current industry pick.",
      fallback_zh = "與目前產業選取一致。"
    )
    match_note <- tags$span(
      style = "font-size:11px; color:#2e7d32; margin-left:8px;",
      match_txt
    )
  } else if (nzchar(as.character(inference$conflicts_with %||% "")[1])) {
    conflict_txt <- .stmt_ind_ui_str(
      "stmt_ind_conflicts", locale = loc,
      fallback_en = "Statement shape differs from the current industry pick (suggestion only; not auto-applied).",
      fallback_zh = "財報結構與目前產業選取不一致（僅建議，不自動覆寫）。"
    )
    match_note <- tags$span(
      style = "font-size:11px; color:#b26a00; margin-left:8px;",
      conflict_txt
    )
  }

  chips <- lapply(seq_len(nrow(cand)), function(i) {
    key <- as.character(cand$industry_key[[i]])[1]
    lab <- if (exists("industry_label", mode = "function")) {
      tryCatch(industry_label(key, locale = loc), error = function(e) key)
    } else {
      key
    }
    if (!nzchar(as.character(lab %||% "")[1])) lab <- key
    why <- if (en) {
      as.character(cand$reason_en[[i]] %||% "")[1]
    } else {
      as.character(cand$reason_zh[[i]] %||% "")[1]
    }
    is_cur <- identical(key, cur)
    btn <- if (!is_cur) {
      tags$button(
        type = "button",
        class = "btn btn-xs btn-default ynow-stmt-ind-apply",
        style = "margin-left:6px; padding:1px 6px; font-size:11px;",
        `data-industry-key` = key,
        onclick = sprintf(
          "Shiny.setInputValue('stmt_industry_apply_key', '%s', {priority:'event'});",
          gsub("'", "", key, fixed = TRUE)
        ),
        apply_lab
      )
    } else {
      NULL
    }
    tags$div(
      class = "ynow-ann-chip ynow-stmt-ind-chip",
      style = paste0(
        "display:inline-block; vertical-align:top; max-width:280px; margin:0 8px 8px 0;",
        if (is_cur) " border:1px solid #2e7d32;" else ""
      ),
      title = why,
      tags$div(
        tags$span(style = "font-weight:700; color:#222;", lab),
        tags$span(style = "font-size:11px; color:#888; margin-left:4px;", key),
        btn
      ),
      if (nzchar(why)) {
        tags$div(
          class = "ynow-stmt-ind-chip-why",
          style = "font-size:10px; color:#666; line-height:1.35; margin-top:3px;",
          why
        )
      }
    )
  })

  tag_els <- NULL
  ptags <- as.character(inference$product_tags %||% character(0))
  if (length(ptags)) {
    tag_els <- lapply(ptags, function(tg) {
      how <- .stmt_ind_product_tag_how(tg, locale = loc, signals = sig)
      tags$span(
        class = "ynow-stmt-ind-ptag",
        style = "display:inline-block; margin:2px 8px 4px 0; padding:3px 8px; font-size:11px; background:#eee; border-radius:3px; color:#444; max-width:340px; vertical-align:top;",
        title = how,
        tags$span(style = "font-weight:600;", .stmt_ind_product_tag_label(tg, locale = loc)),
        tags$span(
          class = "ynow-stmt-ind-ptag-how",
          style = "display:block; font-size:10px; color:#666; margin-top:2px; font-weight:400;",
          how
        )
      )
    })
  }

  tags$div(
    class = "ynow-stmt-ind-hint",
    style = "margin-top:10px; padding-top:8px; border-top:1px dashed #ccc;",
    tags$div(
      style = "font-size:12px; color:#555; margin-bottom:4px;",
      tags$b(id = "ynow_stmt_ind_hint_title", title),
      tags$span(
        style = "font-size:11px; color:#888; margin-left:6px;",
        conf_lab
      ),
      match_note
    ),
    tags$div(
      id = "ynow_stmt_ind_how_legend",
      style = "font-size:10px; color:#888; margin-bottom:6px;",
      how_legend
    ),
    tags$div(class = "ynow-ann-legend", style = "margin:0;", chips),
    if (!is.null(tag_els)) {
      tags$div(style = "margin-top:4px;", tag_els)
    }
  )
}
