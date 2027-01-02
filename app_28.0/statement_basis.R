# Statement basis labels: annual vs cumulative, currency, unit, source.
# Surfaces only read. Valuation math and statement frames are unchanged.

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

.YNOW_STATEMENT_BASIS_SURFACES <- c(
  "company_income", "company_balance", "company_cashflow", "ynow"
)

.YNOW_STATEMENT_TABLE_BY_SURFACE <- c(
  company_income = "Income Statement",
  company_balance = "Balance Sheet",
  company_cashflow = "Cash Flow"
)

.ynow_basis_chr <- function(x, default = "") {
  if (is.null(x) || length(x) < 1L) return(default)
  val <- as.character(x)[1]
  if (is.na(val)) default else val
}

.ynow_basis_collapsed <- function(scraped, table) {
  if (is.null(scraped) || !nzchar(table %||% "")) return(NULL)
  block <- scraped[[table]]
  if (is.data.frame(block)) return(block)
  if (is.list(block) && is.data.frame(block$collapsed)) return(block$collapsed)
  if (is.list(block) && is.data.frame(block$expanded)) return(block$expanded)
  NULL
}

.ynow_basis_has_data_rows <- function(df) {
  is.data.frame(df) && nrow(df) > 0L && ncol(df) >= 2L
}

.ynow_basis_frame_has_facts <- function(df) {
  if (!is.data.frame(df) || nrow(df) < 1L || ncol(df) < 2L) return(FALSE)
  for (j in seq.int(2L, ncol(df))) {
    raw <- df[[j]]
    nums <- suppressWarnings(as.numeric(raw))
    if (any(is.finite(nums))) return(TRUE)
    txt <- trimws(as.character(raw))
    parsed <- suppressWarnings(as.numeric(gsub(",", "", txt, fixed = TRUE)))
    if (any(is.finite(parsed))) return(TRUE)
  }
  FALSE
}

.ynow_basis_tpex_filled <- function(scraped) {
  filled <- attr(scraped, "tpex_filled")
  if (is.null(filled)) return(character(0))
  as.character(filled)
}

.ynow_basis_confirm_consolidation <- function(...) {
  objs <- list(...)
  keys <- c("consolidation", "statement_consolidation", "fs_consolidation")
  pick <- function(val) {
    v <- tolower(trimws(.ynow_basis_chr(val)))
    if (v %in% c("consolidated", "合併", "合并")) return("consolidated")
    if (v %in% c("standalone", "individual", "個體", "个别", "個別")) return("standalone")
    NULL
  }
  walk <- function(obj) {
    if (is.null(obj)) return(NULL)
    for (k in keys) {
      hit <- pick(attr(obj, k, exact = TRUE))
      if (!is.null(hit)) return(hit)
    }
    if (is.list(obj) && !is.data.frame(obj)) {
      for (k in keys) {
        if (!is.null(obj[[k]])) {
          hit <- pick(obj[[k]])
          if (!is.null(hit)) return(hit)
        }
      }
      for (nm in names(obj)) {
        hit <- walk(obj[[nm]])
        if (!is.null(hit)) return(hit)
      }
    }
    if (is.data.frame(obj)) {
      for (k in keys) {
        if (k %in% names(obj)) {
          hit <- pick(obj[[k]][1])
          if (!is.null(hit)) return(hit)
        }
      }
    }
    NULL
  }
  for (obj in objs) {
    hit <- walk(obj)
    if (!is.null(hit)) return(hit)
  }
  "unstated"
}

.ynow_basis_unit <- function(unit = NULL, market_mode = NULL, surface = NULL) {
  u <- tolower(.ynow_basis_chr(unit))
  if (u %in% c("full", "thousands")) return(u)
  # Thousands scaling is a Company table display rule. YNOW reads full
  # session-currency frames and does not divide by 1,000.
  company_surface <- .ynow_basis_chr(surface) %in% c(
    "company_income", "company_balance", "company_cashflow"
  )
  if (isTRUE(company_surface) &&
      exists("should_scale_fs_thousands", mode = "function") &&
      isTRUE(should_scale_fs_thousands(mode = market_mode))) {
    return("thousands")
  }
  "full"
}

.ynow_basis_currency <- function(currency) {
  ccy <- toupper(trimws(.ynow_basis_chr(currency)))
  if (!nzchar(ccy) || identical(ccy, "NA")) return("")
  ccy
}

#' Currency actually left on a scaled statement frame.
#' Failed FX keeps the statement currency on `money_ccy`.
ynow_basis_rendered_currency <- function(df, fallback = "") {
  tagged <- .ynow_basis_currency(attr(df, "money_ccy", exact = TRUE))
  if (nzchar(tagged)) return(tagged)
  tagged <- .ynow_basis_currency(attr(df, "financialCurrency", exact = TRUE))
  if (nzchar(tagged)) return(tagged)
  .ynow_basis_currency(fallback)
}

.ynow_basis_period_keys <- function(df) {
  if (!is.data.frame(df) || ncol(df) < 2L) return(character(0))
  cols <- names(df)[-1]
  if (exists("ynow_fiscal_key", mode = "function")) {
    keys <- ynow_fiscal_key(cols)
    keys[!is.na(keys) & nzchar(keys)]
  } else {
    cols[nzchar(cols)]
  }
}

# YNOW valuation history keeps annual columns and a TPEx calendar year-end
# balance-sheet stock. Interim flow columns and non-year-end stocks are dropped.
.ynow_basis_ynow_keeps_tpex_column <- function(table, key) {
  identical(table, "Balance Sheet") && isTRUE(grepl("-12-31$", key))
}

.ynow_basis_interim_excluded <- function(scraped, frames) {
  filled <- .ynow_basis_tpex_filled(scraped)
  if (!length(filled)) return(FALSE)
  for (tbl in intersect(filled, names(frames))) {
    company_keys <- .ynow_basis_period_keys(.ynow_basis_collapsed(scraped, tbl))
    if (!length(company_keys)) next
    dropped <- vapply(
      company_keys,
      function(k) !isTRUE(.ynow_basis_ynow_keeps_tpex_column(tbl, k)),
      logical(1)
    )
    if (any(dropped)) return(TRUE)
  }
  FALSE
}

.ynow_basis_ynow_source <- function(scraped, frames) {
  filled <- .ynow_basis_tpex_filled(scraped)
  yahoo_facts <- FALSE
  tpex_facts <- FALSE
  for (tbl in names(frames)) {
    if (!isTRUE(.ynow_basis_frame_has_facts(frames[[tbl]]))) next
    if (tbl %in% filled && identical(tbl, "Balance Sheet")) {
      tpex_facts <- TRUE
    } else {
      # TPEx income / cash-flow fills are non-annual, so surviving YNOW facts
      # on those tables come from Yahoo (or another annual source).
      yahoo_facts <- TRUE
    }
  }
  if (isTRUE(yahoo_facts)) return("yahoo")
  if (isTRUE(tpex_facts)) return("tpex_summary")
  "unknown"
}

.ynow_basis_record <- function(period_kind, currency, unit, source, consolidation,
                               interim_excluded, surface) {
  list(
    period_kind = period_kind,
    currency = currency,
    unit = unit,
    source = source,
    consolidation = consolidation,
    interim_excluded = isTRUE(interim_excluded),
    surface = surface
  )
}

#' Build the typed statement-basis record for one surface.
#'
#' Company surfaces label the collapsed table the DT renders.
#' YNOW labels the annual fiscal-history frames (`allow_interim=FALSE`).
ynow_statement_basis <- function(surface,
                                 scraped = NULL,
                                 collapsed = NULL,
                                 ynow_is = NULL,
                                 ynow_bs = NULL,
                                 ynow_cf = NULL,
                                 currency = NULL,
                                 unit = NULL,
                                 market_mode = NULL) {
  surface <- .ynow_basis_chr(surface)
  if (!surface %in% .YNOW_STATEMENT_BASIS_SURFACES) {
    stop("Unknown statement basis surface: ", surface)
  }
  unit <- .ynow_basis_unit(unit, market_mode, surface)
  currency <- .ynow_basis_currency(currency)
  filled <- .ynow_basis_tpex_filled(scraped)

  if (identical(surface, "ynow")) {
    frames <- list(
      "Income Statement" = ynow_is,
      "Balance Sheet" = ynow_bs,
      "Cash Flow" = ynow_cf
    )
    has_annual <- any(vapply(frames, .ynow_basis_frame_has_facts, logical(1)))
    interim_excluded <- .ynow_basis_interim_excluded(scraped, frames)
    period_kind <- if (isTRUE(has_annual)) "annual" else "unknown"
    source <- .ynow_basis_ynow_source(scraped, frames)
    consol <- .ynow_basis_confirm_consolidation(scraped, ynow_is, ynow_bs, ynow_cf)
    return(.ynow_basis_record(
      period_kind, currency, unit, source, consol, interim_excluded, surface
    ))
  }

  table <- unname(.YNOW_STATEMENT_TABLE_BY_SURFACE[[surface]])
  df <- collapsed
  if (is.null(df)) df <- .ynow_basis_collapsed(scraped, table)
  tpex_here <- table %in% filled
  has_rows <- .ynow_basis_has_data_rows(df)
  if (isTRUE(tpex_here) && isTRUE(has_rows)) {
    period_kind <- "cumulative"
    source <- "tpex_summary"
  } else if (isTRUE(has_rows)) {
    period_kind <- "annual"
    source <- "yahoo"
  } else {
    period_kind <- "unknown"
    source <- "unknown"
  }
  consol <- .ynow_basis_confirm_consolidation(scraped, df)
  .ynow_basis_record(
    period_kind, currency, unit, source, consol, FALSE, surface
  )
}

.ynow_basis_ui_str <- function(key, locale) {
  if (exists("ui_str", mode = "function")) {
    return(ui_str(key, locale))
  }
  key
}

#' One-line statement basis label in en-US or zh-TW.
ynow_statement_basis_text <- function(basis, locale = "en") {
  if (!is.list(basis)) {
    basis <- .ynow_basis_record("unknown", "", "full", "unknown", "unstated", FALSE, "ynow")
  }
  loc <- if (exists("normalize_ui_locale", mode = "function")) {
    tryCatch(normalize_ui_locale(locale), error = function(e) "en")
  } else {
    as.character(locale %||% "en")[1]
  }
  period_key <- switch(
    .ynow_basis_chr(basis$period_kind, "unknown"),
    annual = "fs_basis_period_annual",
    cumulative = "fs_basis_period_cumulative",
    "fs_basis_period_unknown"
  )
  source_key <- switch(
    .ynow_basis_chr(basis$source, "unknown"),
    yahoo = "fs_basis_source_yahoo",
    tpex_summary = "fs_basis_source_tpex",
    "fs_basis_source_unknown"
  )
  ccy <- .ynow_basis_currency(basis$currency)
  ccy_txt <- if (nzchar(ccy)) {
    paste(.ynow_basis_ui_str("fs_basis_currency", loc), ccy)
  } else {
    .ynow_basis_ui_str("fs_basis_currency_unknown", loc)
  }
  thousands <- identical(.ynow_basis_chr(basis$unit), "thousands")
  unit_txt <- if (!nzchar(ccy)) {
    .ynow_basis_ui_str("fs_basis_unit_unknown", loc)
  } else if (isTRUE(thousands)) {
    paste0(
      .ynow_basis_ui_str("fs_basis_unit", loc), " ",
      ccy, " ",
      .ynow_basis_ui_str("fs_basis_unit_thousands", loc),
      .ynow_basis_ui_str("fs_basis_unit_except", loc)
    )
  } else {
    paste(.ynow_basis_ui_str("fs_basis_unit", loc), ccy)
  }
  parts <- c(
    .ynow_basis_ui_str(period_key, loc),
    ccy_txt,
    unit_txt,
    paste(.ynow_basis_ui_str("fs_basis_source", loc), .ynow_basis_ui_str(source_key, loc))
  )
  consol <- .ynow_basis_chr(basis$consolidation, "unstated")
  if (identical(consol, "consolidated")) {
    parts <- c(parts, .ynow_basis_ui_str("fs_basis_consol_consolidated", loc))
  } else if (identical(consol, "standalone")) {
    parts <- c(parts, .ynow_basis_ui_str("fs_basis_consol_standalone", loc))
  }
  if (isTRUE(basis$interim_excluded)) {
    parts <- c(parts, .ynow_basis_ui_str("fs_basis_interim_excluded", loc))
  }
  paste(parts, collapse = " · ")
}

#' Compact one-line UI node with a stable element id.
ynow_statement_basis_ui <- function(basis, locale = "en", element_id) {
  txt <- ynow_statement_basis_text(basis, locale)
  htmltools::tags$p(
    id = element_id,
    class = "ynow-fs-basis-label",
    style = "margin: 0 0 8px 0; color: #555; font-size: 12px; line-height: 1.4;",
    txt
  )
}
