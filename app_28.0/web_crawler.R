# ==========================================
# web_crawler.R - 資料抓取（純 yfinance；套件由 global.R 載入）
# ==========================================
#
# Cache architecture (strict fast vs slow — do not mix TTLs):
#
#   SLOW (fundamentals): income / balance / cash flow, SEC notes, industry labels.
#     Change cadence = quarter / year. Disk memoise stays ≥24h (L1). When Postgres
#     is configured (YNOW_DB_*), statements are also stored in ynow_market_cache
#     for 90 days so the next user reads the database instead of Yahoo.
#
#   FAST (market / macro): live quotes, Rf (10Y), USD/TWD FX.
#     High-frequency; drives CAPM Ke, MOS vs market, and sensitivity baselines.
#     Local/dev: cache_mem ≤15m. Hosted / YNOW_CACHE_ROOT / YNOW_FAST_CACHE_DIR:
#     cache_disk ≤15m so workers on the same host share quote/Rf/FX hits.
#     That fast disk is not the slow statement cache. ynow_memoise() is the
#     only memoise call in this file. ynow_cache_bind() refuses every fast
#     kind (quote, Rf, FX) on .ynow_slow_cache and on that cache's directory.
#     See docs/cache-tiers.md.
#     Price history used for Rolling β is a daily Postgres row (not a quarterly
#     statement). Short windows (1d–3mo) stay on the 15m quote tier.
#
# Yahoo commercial hardening:
#   - Shared sticky dirs (YNOW_CACHE_ROOT or hosted /tmp/ynow_cache) cut miss storms.
#   - Cross-process min-interval gate (see .ynow_yahoo_gate_acquire / deep_scraper)
#     spaces live Yahoo HTTP so concurrent sessions do not burst into 429.
#
# ==========================================

if (!exists(".ynow_log", mode = "function")) {
  .ynow_log <- function(...) invisible(NULL)
}

# ==========================================
# 🚀 1. Fast vs slow caches + Python scraper init
# ==========================================
.YNOW_CACHE_FAST_TTL_SEC <- 15L * 60L      # 15 minutes — prices / Rf / FX
.YNOW_CACHE_SLOW_TTL_SEC <- 24L * 3600L    # 24 hours — statements / filings

#' Hosted / forced shared-cache mode (shinyapps workers share /tmp).
.ynow_shared_cache_enabled <- function() {
  if (identical(Sys.getenv("YNOW_FORCE_SHARED_CACHE"), "1")) return(TRUE)
  if (identical(Sys.getenv("YNOW_FORCE_SHARED_CACHE"), "0")) return(FALSE)
  if (exists(".ynow_is_hosted_connect", mode = "function")) {
    return(isTRUE(.ynow_is_hosted_connect()))
  }
  grepl("shinyapps", Sys.getenv("HOSTNAME"), ignore.case = TRUE) ||
    grepl("shinyapps", Sys.getenv("R_CONFIG_ACTIVE"), ignore.case = TRUE) ||
    identical(Sys.getenv("FORCE_SHINYAPPS_PYTHON"), "1")
}

#' Optional shared root for fast + slow + Yahoo gate stamp files.
.ynow_cache_root <- function() {
  override <- Sys.getenv("YNOW_CACHE_ROOT", unset = "")
  if (nzchar(override)) {
    d <- override
  } else if (isTRUE(.ynow_shared_cache_enabled())) {
    d <- file.path("/tmp", "ynow_cache")
  } else {
    d <- file.path(tempdir(), "ynow_cache")
  }
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  normalizePath(d, winslash = "/", mustWork = FALSE)
}

.ynow_slow_cache_dir <- function() {
  # YNOW_SLOW_CACHE_DIR wins; else shared root/slow (hosted sticky) or temp.
  override <- Sys.getenv("YNOW_SLOW_CACHE_DIR", unset = "")
  d <- if (nzchar(override)) {
    override
  } else {
    file.path(.ynow_cache_root(), "slow")
  }
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

.ynow_fast_cache_dir <- function() {
  override <- Sys.getenv("YNOW_FAST_CACHE_DIR", unset = "")
  d <- if (nzchar(override)) {
    override
  } else {
    file.path(.ynow_cache_root(), "fast")
  }
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

.ynow_use_shared_fast_disk <- function() {
  nzchar(Sys.getenv("YNOW_FAST_CACHE_DIR", unset = "")) ||
    nzchar(Sys.getenv("YNOW_CACHE_ROOT", unset = "")) ||
    isTRUE(.ynow_shared_cache_enabled())
}

.ynow_fast_cache <- if (isTRUE(.ynow_use_shared_fast_disk())) {
  tryCatch({
    cachem::cache_disk(
      dir = .ynow_fast_cache_dir(),
      max_size = 96 * 1024^2,
      max_age = .YNOW_CACHE_FAST_TTL_SEC,
      destroy_on_finalize = FALSE
    )
  }, error = function(e) {
    .ynow_log("⚠️ fast cache_disk unavailable; falling back to cache_mem @ 15m: ", e$message)
    cachem::cache_mem(
      max_size = 48 * 1024^2,
      max_age = .YNOW_CACHE_FAST_TTL_SEC
    )
  })
} else {
  cachem::cache_mem(
    max_size = 48 * 1024^2,
    max_age = .YNOW_CACHE_FAST_TTL_SEC
  )
}

.ynow_slow_cache <- tryCatch({
  cachem::cache_disk(
    dir = .ynow_slow_cache_dir(),
    max_size = 512 * 1024^2,
    max_age = .YNOW_CACHE_SLOW_TTL_SEC,
    destroy_on_finalize = FALSE
  )
}, error = function(e) {
  .ynow_log("⚠️ slow cache_disk unavailable; falling back to cache_mem @ 24h: ", e$message)
  cachem::cache_mem(
    max_size = 128 * 1024^2,
    max_age = .YNOW_CACHE_SLOW_TTL_SEC
  )
})

# Historical name `my_cache` = FAST tier only (Rf / FX / live quotes).
# Fundamentals must use `.ynow_slow_cache` — never park statements here.
my_cache <- .ynow_fast_cache

# One table owns which payload may use which tier.
# Fast kinds must not bind to the slow statement cache object or its directory.
.YNOW_CACHE_KIND_TIER <- c(
  quote = "fast",
  rf = "fast",
  fx = "fast",
  statement = "slow",
  sec = "slow",
  industry = "slow",
  logo = "slow"
)

.ynow_cache_on_slow_tier <- function(cache) {
  if (identical(cache, .ynow_slow_cache)) return(TRUE)
  info <- tryCatch(cache$info(), error = function(e) NULL)
  dir <- if (is.list(info)) info$dir else NULL
  if (is.null(dir) || !is.character(dir) || !nzchar(dir[1])) return(FALSE)
  slow <- tryCatch(
    normalizePath(.ynow_slow_cache_dir(), winslash = "/", mustWork = FALSE),
    error = function(e) ""
  )
  got <- tryCatch(
    normalizePath(dir[1], winslash = "/", mustWork = FALSE),
    error = function(e) ""
  )
  nzchar(slow) && nzchar(got) && identical(got, slow)
}

#' Return the cache for `kind`. A fast kind on the slow statement cache errors.
ynow_cache_bind <- function(kind, cache = NULL) {
  kind <- tolower(trimws(as.character(kind)[1]))
  if (is.na(kind)) kind <- ""
  tier <- unname(.YNOW_CACHE_KIND_TIER[[kind]])
  if (is.null(tier) || !nzchar(tier)) {
    stop("Unknown cache kind: ", kind, call. = FALSE)
  }
  if (is.null(cache)) {
    cache <- if (identical(tier, "fast")) .ynow_fast_cache else .ynow_slow_cache
  }
  if (identical(tier, "fast") && isTRUE(.ynow_cache_on_slow_tier(cache))) {
    stop(structure(
      list(
        message = paste0(
          "Refusing to park fast cache kind '", kind,
          "' on the slow statement cache"
        ),
        call = NULL
      ),
      class = c("ynow_cache_tier_error", "simpleError", "error", "condition")
    ))
  }
  cache
}

#' Memoise `fn` on the tier for `kind`.
ynow_memoise <- function(fn, kind) {
  memoise::memoise(fn, cache = ynow_cache_bind(kind))
}

# ==========================================
# Yahoo cross-process rate gate (R-native paths: Lab crumb / quoteSummary)
# Python yfinance paths use the matching gate in deep_scraper.py.
# ==========================================
.ynow_yahoo_gate_dir <- function() {
  override <- Sys.getenv("YNOW_YAHOO_GATE_DIR", unset = "")
  d <- if (nzchar(override)) override else file.path(.ynow_cache_root(), "yahoo_gate")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

.ynow_yahoo_min_interval_sec <- function() {
  ms <- suppressWarnings(as.numeric(Sys.getenv("YNOW_YAHOO_MIN_INTERVAL_MS", unset = "350"))[1])
  if (!is.finite(ms) || ms < 0) ms <- 350
  ms / 1000
}

.ynow_yahoo_gate_enabled <- function() {
  v <- tolower(trimws(Sys.getenv("YNOW_YAHOO_GATE", unset = "1")))
  !v %in% c("0", "false", "off", "no")
}

#' Space live Yahoo HTTP across workers (dir lock + min interval).
#' @return invisible TRUE when a slot was taken (or gate disabled).
.ynow_yahoo_gate_acquire <- function(timeout_sec = 30) {
  if (!isTRUE(.ynow_yahoo_gate_enabled())) return(invisible(FALSE))
  min_gap <- .ynow_yahoo_min_interval_sec()
  if (!is.finite(min_gap) || min_gap <= 0) return(invisible(TRUE))

  gdir <- .ynow_yahoo_gate_dir()
  lock_dir <- file.path(gdir, "yahoo_gate.lock.d")
  stamp_path <- file.path(gdir, "yahoo_gate.last")
  deadline <- Sys.time() + max(1, as.numeric(timeout_sec)[1])

  got <- FALSE
  while (Sys.time() <= deadline) {
    # POSIX-atomic: mkdir succeeds for exactly one waiter.
    if (isTRUE(dir.create(lock_dir, showWarnings = FALSE))) {
      got <- TRUE
      break
    }
    # Stale lock from a killed worker: drop after 60s so the gate cannot wedge.
    info <- tryCatch(file.info(lock_dir), error = function(e) NULL)
    mtime <- if (!is.null(info)) info$mtime[1] else NA
    if (!is.na(mtime) && is.finite(as.numeric(difftime(Sys.time(), mtime, units = "secs"))) &&
        as.numeric(difftime(Sys.time(), mtime, units = "secs")) > 60) {
      try(unlink(lock_dir, recursive = TRUE), silent = TRUE)
    }
    Sys.sleep(0.05)
  }
  if (!isTRUE(got)) {
    .ynow_log("⚠️ Yahoo gate lock timeout; proceeding without spacing")
    return(invisible(FALSE))
  }

  on.exit(try(unlink(lock_dir, recursive = TRUE), silent = TRUE), add = FALSE)

  last <- NA_real_
  if (file.exists(stamp_path)) {
    raw <- tryCatch(readLines(stamp_path, n = 1L, warn = FALSE), error = function(e) "")
    last <- suppressWarnings(as.numeric(raw[1]))
  }
  now <- as.numeric(Sys.time())
  if (is.finite(last) && last > 0) {
    wait <- min_gap - (now - last)
    if (is.finite(wait) && wait > 0) Sys.sleep(wait)
  }
  tryCatch(
    writeLines(format(as.numeric(Sys.time()), scientific = FALSE), stamp_path),
    error = function(e) NULL
  )
  invisible(TRUE)
}

#' Inspect cache tier TTLs / shared mode / Yahoo gate (tests / diagnostics).
ynow_cache_tier_info <- function() {
  list(
    fast_ttl_sec = as.integer(.YNOW_CACHE_FAST_TTL_SEC),
    slow_ttl_sec = as.integer(.YNOW_CACHE_SLOW_TTL_SEC),
    fast_class = paste(class(.ynow_fast_cache), collapse = "/"),
    slow_class = paste(class(.ynow_slow_cache), collapse = "/"),
    slow_dir = tryCatch(.ynow_slow_cache_dir(), error = function(e) NA_character_),
    fast_dir = tryCatch(.ynow_fast_cache_dir(), error = function(e) NA_character_),
    cache_root = tryCatch(.ynow_cache_root(), error = function(e) NA_character_),
    fast_shared_disk = isTRUE(.ynow_use_shared_fast_disk()) &&
      grepl("cache_disk", paste(class(.ynow_fast_cache), collapse = "/"), fixed = TRUE),
    statement_db_ttl_sec = if (exists("ynow_market_statement_ttl_sec", mode = "function")) {
      ynow_market_statement_ttl_sec()
    } else {
      90L * 86400L
    },
    price_day_ttl_sec = if (exists("ynow_market_price_day_ttl_sec", mode = "function")) {
      ynow_market_price_day_ttl_sec()
    } else {
      86400L
    },
    yahoo_gate_enabled = isTRUE(.ynow_yahoo_gate_enabled()),
    yahoo_min_interval_ms = as.integer(round(.ynow_yahoo_min_interval_sec() * 1000)),
    yahoo_gate_dir = tryCatch(.ynow_yahoo_gate_dir(), error = function(e) NA_character_)
  )
}

# 勿在 source 時呼叫 py_available(initialize=TRUE)：可能直接 abort worker → shinyapps 500。
# Persist reticulate exports here: source_python() defaults to envir=parent.frame();
# delayed load from inside .ensure_* must bind into this module env, not a temp frame.
.py_scraper_env <- environment()
.py_scraper_ready <- FALSE
.py_scraper_fn_ready <- function() {
  exists(
    "scrape_all_financials",
    envir = .py_scraper_env,
    inherits = FALSE,
    mode = "function"
  )
}
.ensure_python_scraper <- function() {
  if (isTRUE(.py_scraper_ready) && isTRUE(.py_scraper_fn_ready())) {
    return(TRUE)
  }
  if (identical(Sys.getenv("YNOW_DEBUG_SKIP_PY"), "1")) return(FALSE)
  ok <- FALSE
  tryCatch({
    if (exists(".ynow_ensure_python", mode = "function")) {
      if (!isTRUE(.ynow_ensure_python())) return(FALSE)
    }
    ok <- isTRUE(reticulate::py_available(initialize = FALSE))
    if (!ok) {
      suppressMessages(reticulate::py_config())
      ok <- isTRUE(reticulate::py_available(initialize = FALSE))
    }
    if (ok) {
      reticulate::source_python("deep_scraper.py", envir = .py_scraper_env)
      # Optional: company-name logo tint (Pillow). Fail soft if missing.
      tryCatch(
        reticulate::source_python("corp_logo_colors.py", envir = .py_scraper_env),
        error = function(e) {
          .ynow_log("⚠️ corp_logo_colors.py 載入失敗: ", e$message)
        }
      )
      .py_scraper_ready <<- TRUE
    }
  }, error = function(e) {
    .ynow_log("⚠️ Python 爬蟲延遲載入失敗: ", e$message)
    ok <<- FALSE
  })
  isTRUE(ok) && isTRUE(.py_scraper_fn_ready())
}

# Source-time reticulate probes removed: shinyapps must Listen before Python.

.empty_summary <- function(stock_code, company_name = NULL) {
  df <- data.frame(
    Item = character(0),
    Value = character(0),
    stringsAsFactors = FALSE
  )
  attr(df, "company_name") <- if (is.null(company_name) || !nzchar(company_name)) {
    stock_code
  } else {
    as.character(company_name)
  }
  q_ccy <- if (grepl("\\.(TW|TWO)$", stock_code, ignore.case = TRUE)) "TWD" else "USD"
  # Unknown reporting currency → NA (do not copy quote — ADR must not assume USD=USD).
  f_ccy <- if (grepl("\\.(TW|TWO)$", stock_code, ignore.case = TRUE)) "TWD" else NA_character_
  attr(df, "currency") <- q_ccy
  attr(df, "financialCurrency") <- f_ccy
  df
}

ynow_attach_fiscal_dividends <- function(res, events) {
  # Allocate actual ex-date payments only between adjacent verified annual
  # fiscal endpoints. Calendar-year or cross-year estimates are forbidden.
  if (!is.null(events) && is.data.frame(events) && nrow(events) &&
      all(c("Date", "Dividend") %in% names(events))) {
    endpoints <- unique(unlist(lapply(c("Income Statement", "Cash Flow"), function(table) {
      d <- tryCatch(res[[table]]$expanded, error = function(e) NULL)
      if (!is.data.frame(d) || ncol(d) < 2L) return(as.Date(character()))
      as.Date(names(d)[-1], tryFormats = c("%m/%d/%Y", "%Y-%m-%d"))
    })))
    endpoints <- sort(as.Date(endpoints, origin = "1970-01-01"), decreasing = TRUE)
    endpoints <- endpoints[!is.na(endpoints)]
    event_dates <- as.Date(events$Date)
    event_values <- suppressWarnings(as.numeric(events$Dividend))
    if (length(endpoints) >= 2L) {
      values <- vapply(seq_len(length(endpoints) - 1L), function(i) {
        hit <- is.finite(event_values) & event_dates > endpoints[i + 1L] &
          event_dates <= endpoints[i]
        if (any(hit, na.rm = TRUE)) sum(event_values[hit], na.rm = TRUE) else NA_real_
      }, numeric(1))
      dividends <- data.frame(Breakdown = "Cash DPS By Ex Date", check.names = FALSE)
      for (i in seq_along(values)) dividends[[format(endpoints[i], "%m/%d/%Y")]] <- values[i]
      attr(dividends, "money_ccy") <- attr(res, "currency")
      attr(dividends, "financialCurrency") <- attr(res, "currency")
      res$Dividends <- dividends
    }
  }
  res
}

.ynow_dividends_attached <- function(res) {
  div <- tryCatch(res[["Dividends"]], error = function(e) NULL)
  is.data.frame(div) && nrow(div) > 0L && ncol(div) > 1L
}

#' Search / single-ticker: if Ranking cached statements without the dividend
#' series, attach it once without re-scraping IS/BS/CF.
.ynow_ensure_statement_dividends <- function(res, stock_code) {
  if (is.null(res) || !is.list(res)) return(res)
  if (isTRUE(.ynow_dividends_attached(res))) return(res)
  if (!isTRUE(.ensure_python_scraper())) return(res)
  if (!exists("scrape_dividend_events", mode = "function")) return(res)
  events <- tryCatch(scrape_dividend_events(stock_code), error = function(e) NULL)
  ynow_attach_fiscal_dividends(res, events)
}

# One original-source operation shared by normal fetches and all-parameter recovery.
fetch_financial_statements_source <- function(stock_code) {
  if (!isTRUE(.ensure_python_scraper())) stop("Financial statement provider unavailable")
  res <- normalize_all_financials(scrape_all_financials(stock_code))
  # Ranking F-Score/FV reads Cash Dividends Paid from the cash-flow statement.
  # Skip the extra Yahoo gate for dividend events during the 100-name screen;
  # Search attaches dividends lazily via .ynow_ensure_statement_dividends.
  if (isTRUE(getOption("ynow.ranking_screen", FALSE))) {
    attr(res, "dividends_deferred") <- TRUE
    return(res)
  }
  events <- tryCatch(scrape_dividend_events(stock_code), error = function(e) NULL)
  ynow_attach_fiscal_dividends(res, events)
}

# SLOW: quarterly/annual statements (24h disk).
# Important: never leave EMPTY frames in the slow cache — Yahoo rate-limits and
# transient misses would otherwise poison Multiples / DCF for 24h.
.scrape_financials_uncached <- function(stock_code) {
  tk <- toupper(trimws(as.character(stock_code %||% "")[1]))
  stmt_key <- paste0("stmt:", tk)
  if (nzchar(tk) && exists("ynow_market_cache_get", mode = "function")) {
    hit <- tryCatch(
      ynow_market_cache_get(stmt_key, ynow_market_cache_ttl("statement")),
      error = function(e) NULL
    )
    empty_fn <- if (exists("financials_is_bs_cf_all_empty", mode = "function")) {
      financials_is_bs_cf_all_empty
    } else {
      function(x) FALSE
    }
    if (!is.null(hit) && !isTRUE(empty_fn(hit))) {
      attr(hit, "statement_cache_origin") <- "persistent_cache"
      # Hits were stored only after a live normalize; mark so Search recovery
      # (ynow_server original_source) does not re-scrape on every session.
      attr(hit, "integrity_original_checked") <- TRUE
      cleaner_ver <- suppressWarnings(
        as.integer(attr(hit, "statement_cleaner_version") %||% NA_integer_)[1]
      )
      need_renorm <- exists("normalize_all_financials", mode = "function") &&
        exists("YNOW_STATEMENT_CLEANER_VERSION") &&
        !identical(cleaner_ver, as.integer(YNOW_STATEMENT_CLEANER_VERSION)[1])
      if (isTRUE(need_renorm)) {
        hit <- normalize_all_financials(hit)
        attr(hit, "statement_cache_origin") <- "persistent_cache"
        attr(hit, "integrity_original_checked") <- TRUE
        if (exists("ynow_market_cache_put", mode = "function")) {
          tryCatch(
            ynow_market_cache_put(stmt_key, "statement", tk, hit),
            error = function(e) NULL
          )
        }
      }
      return(hit)
    }
  }
  res <- fetch_financial_statements_source(stock_code)
  attr(res, "statement_cache_origin") <- "original_source"
  attr(res, "integrity_original_checked") <- TRUE
  empty_fn2 <- if (exists("financials_is_bs_cf_all_empty", mode = "function")) {
    financials_is_bs_cf_all_empty
  } else {
    function(x) FALSE
  }
  if (nzchar(tk) && !is.null(res) && !isTRUE(empty_fn2(res)) &&
      exists("ynow_market_cache_put", mode = "function")) {
    tryCatch(
      ynow_market_cache_put(stmt_key, "statement", tk, res),
      error = function(e) NULL
    )
  }
  res
}

.cached_scrape_financials_memo <- ynow_memoise(
  .scrape_financials_uncached,
  "statement"
)
# Do not memoise::forget at source time: forget() resets the whole shared
# cachem tier, wiping sticky hosted hits for every other memoised key.

#' Config-driven local ordinary share ticker for ADRs (HTCDI issuers).
#' Not a valuation formula branch — only used when Yahoo returns empty statements
#' for the quoted ticker and a local ordinary listing is known.
lookup_statement_fallback_ticker <- function(stock_code) {
  tk <- toupper(trimws(as.character(stock_code %||% "")[1]))
  if (!nzchar(tk)) return("")
  if (!exists("htcdi_find_issuer", mode = "function")) return("")
  iss <- tryCatch(htcdi_find_issuer(tk), error = function(e) NULL)
  if (is.null(iss)) return("")
  itype <- toupper(as.character(iss$instrument_type %||% "")[1])
  if (!identical(itype, "ADR")) return("")
  loc <- as.character(iss$local_ordinary_ticker %||% "")[1]
  loc <- toupper(trimws(loc))
  if (!nzchar(loc) || identical(loc, tk)) return("")
  loc
}

.drop_financials_cache_key <- function(stock_code) {
  tryCatch(
    memoise::drop_cache(.cached_scrape_financials_memo)(stock_code),
    error = function(e) NULL
  )
  invisible(NULL)
}

.stamp_financials_fallback <- function(res, source_ticker, reason = "local_ordinary") {
  if (is.null(res)) return(res)
  attr(res, "statement_source_ticker") <- as.character(source_ticker)[1]
  attr(res, "statement_fallback") <- as.character(reason)[1]
  res
}

#' Public financials fetch: memoised when non-empty; empty results are not kept.
#' When the quoted ticker yields empty IS/BS/CF, retry via ADR local ordinary
#' ticker from HTCDI config (e.g. TSM → 2330.TW) — generic, not ticker-hardcoded.
#'
#' `retry_empty`: when NULL, follows `options(ynow.ranking_screen)`. Ranking
#' sets that option so a 429/empty body does not immediately re-hit Yahoo for
#' each of the 100 names. Search / single-ticker paths keep the retry.
cached_scrape_financials <- function(stock_code, retry_empty = NULL) {
  stock_code <- as.character(stock_code %||% "")[1]
  if (!nzchar(stock_code)) stop("stock_code is empty")
  if (is.null(retry_empty)) {
    retry_empty <- !isTRUE(getOption("ynow.ranking_screen", FALSE))
  }

  res <- tryCatch(
    .cached_scrape_financials_memo(stock_code),
    error = function(e) e
  )
  if (inherits(res, "error")) stop(res)

  empty_fn <- if (exists("financials_is_bs_cf_all_empty", mode = "function")) {
    financials_is_bs_cf_all_empty
  } else {
    function(x) TRUE
  }

  if (!isTRUE(empty_fn(res))) {
    if (!isTRUE(getOption("ynow.ranking_screen", FALSE))) {
      res <- .ynow_ensure_statement_dividends(res, stock_code)
    }
    return(res)
  }

  # Drop poisoned empty entry (rate-limit / transient miss).
  .drop_financials_cache_key(stock_code)

  .finish_nonempty <- function(x, src_tk = stock_code) {
    if (!isTRUE(getOption("ynow.ranking_screen", FALSE))) {
      x <- .ynow_ensure_statement_dividends(x, src_tk)
    }
    x
  }

  alt <- lookup_statement_fallback_ticker(stock_code)
  if (nzchar(alt)) {
    .ynow_log(paste("↩️  quoted ticker statements empty; trying local ordinary:", alt))
    res_alt <- tryCatch(
      .cached_scrape_financials_memo(alt),
      error = function(e) NULL
    )
    if (!is.null(res_alt) && !isTRUE(empty_fn(res_alt))) {
      return(.stamp_financials_fallback(
        .finish_nonempty(res_alt, alt), alt, "local_ordinary"
      ))
    }
    if (!is.null(res_alt) && isTRUE(empty_fn(res_alt))) {
      .drop_financials_cache_key(alt)
    }
    if (isTRUE(retry_empty)) {
      # One uncached retry on ordinary (avoids serving a just-dropped empty memo).
      res_alt2 <- tryCatch(.scrape_financials_uncached(alt), error = function(e) NULL)
      if (!is.null(res_alt2) && !isTRUE(empty_fn(res_alt2))) {
        return(.stamp_financials_fallback(
          .finish_nonempty(res_alt2, alt), alt, "local_ordinary_uncached"
        ))
      }
    }
  }

  if (!isTRUE(retry_empty)) {
    return(res)
  }

  # Uncached retry on the quoted ticker itself (after dropping empty memo).
  res2 <- tryCatch(.scrape_financials_uncached(stock_code), error = function(e) res)
  if (!isTRUE(empty_fn(res2))) {
    return(.finish_nonempty(res2, stock_code))
  }
  res2
}

# ==========================================
# 🏭 2. 公司／產業資訊
# ==========================================
get_yahoo_industry <- function(stock_code) {
  .ynow_log(paste("🔍 正在透過 yfinance 抓取公司與產業資訊:", stock_code))

  result <- tryCatch({
    # 啟動期可能延遲載入 deep_scraper；與財報路徑一樣先 ensure，否則 Sector/Industry 會一直 N/A
    if (!isTRUE(.ensure_python_scraper()) ||
        !exists("fast_get_company_info", envir = .py_scraper_env, inherits = FALSE, mode = "function")) {
      stop("fast_get_company_info 未載入（Python / reticulate 失敗）")
    }
    info <- fast_get_company_info(stock_code)
    sector <- info$sector
    industry <- info$industry
    company_name <- info$company_name
    display_text <- paste0("Sector: ", sector, " | Industry: ", industry)
    .py_chr <- function(x) {
      s <- trimws(as.character(x %||% "")[1])
      if (is.na(s) || !nzchar(s) || identical(s, "None") || identical(s, "NULL")) "" else s
    }
    emp_raw <- info$employees
    employees <- suppressWarnings(as.numeric(emp_raw))
    if (!is.finite(employees) || employees <= 0) employees <- NA_real_
    list(
      company_name = company_name,
      sector = sector,
      industry = industry,
      display_text = display_text,
      summary = .py_chr(info$summary),
      website = .py_chr(info$website),
      country = .py_chr(info$country),
      city = .py_chr(info$city),
      exchange = .py_chr(info$exchange),
      employees = employees
    )
  }, error = function(e) {
    .ynow_log("⚠️ 產業資訊抓取失敗: ", e$message)
    list(
      company_name = stock_code,
      sector = "N/A",
      industry = "N/A",
      display_text = "Sector: N/A | Industry: N/A",
      summary = "",
      website = "",
      country = "",
      city = "",
      exchange = "",
      employees = NA_real_
    )
  })

  result
}

# SLOW: sector / industry labels (rarely change within a day)
cached_get_yahoo_industry <- ynow_memoise(get_yahoo_industry, "industry")

# ==========================================
# 🎨 Company full-name tint from official logo (≤2 primary colors)
# ==========================================
.normalize_logo_hex <- function(cols) {
  cols <- trimws(as.character(unlist(cols, use.names = FALSE)))
  cols <- cols[!is.na(cols) & nzchar(cols)]
  cols <- cols[grepl("^#[0-9A-Fa-f]{6}$", cols)]
  unique(toupper(head(cols, 2L)))
}

#' Near-black brand swatch? (single-color black logos pad with white, not black.)
.is_near_black_hex <- function(hex) {
  hex <- toupper(trimws(as.character(hex %||% "")[1]))
  if (!grepl("^#[0-9A-F]{6}$", hex)) return(FALSE)
  r <- strtoi(substr(hex, 2L, 3L), 16L)
  g <- strtoi(substr(hex, 4L, 5L), 16L)
  b <- strtoi(substr(hex, 6L, 7L), 16L)
  isTRUE(max(r, g, b, na.rm = TRUE) <= 40L)
}

#' Brand palette must be 0 or 2 colors for dual-tone surfaces (charts / KPI).
#' Single brand → pad black; single near-black brand → pad white.
#' Company full-name uses raw mono (see `.is_logo_mono_brand`) instead of this pad.
.ensure_logo_color_pair <- function(cols) {
  cols <- .normalize_logo_hex(cols)
  if (length(cols) == 1L) {
    pad <- if (isTRUE(.is_near_black_hex(cols[[1]]))) "#FFFFFF" else "#000000"
    return(c(cols[[1]], pad))
  }
  cols
}

#' True when the brand primary palette is a single color (monochrome).
.is_logo_mono_brand <- function(cols) {
  identical(length(.normalize_logo_hex(cols)), 1L)
}

#' Resolve up to two primary logo colors for a ticker (Search corp-name tint).
#' @return character vector length 0–2 of "#RRGGBB" (raw; not pad-filled).
#'   Mono brands stay length 1 so the company full name can use a solid tint.
get_corp_logo_colors <- function(stock_code, website = NULL) {
  tk <- trimws(as.character(stock_code %||% "")[1])
  if (!nzchar(tk)) return(character(0))
  if (!isTRUE(.ensure_python_scraper()) ||
      !exists("resolve_corp_logo_colors", envir = .py_scraper_env,
              inherits = FALSE, mode = "function")) {
    return(character(0))
  }
  py_fn <- get("resolve_corp_logo_colors", envir = .py_scraper_env, inherits = FALSE)
  web <- trimws(as.character(website %||% "")[1])
  res <- tryCatch(
    {
      if (nzchar(web)) py_fn(tk, website = web, max_colors = 2L) else py_fn(tk, max_colors = 2L)
    },
    error = function(e) {
      .ynow_log("⚠️ logo colors failed for ", tk, ": ", e$message)
      NULL
    }
  )
  if (is.null(res)) return(character(0))
  cols <- tryCatch({
    if (is.list(res) && !is.null(res$colors)) res$colors else res
  }, error = function(e) NULL)
  .normalize_logo_hex(cols)
}

# Brand colors change rarely — share the slow (disk) cache with industry labels.
# Never retain empty results: Python-not-ready / transient logo misses would
# otherwise poison company-name + quote KPI brand chrome for 24h.
.cached_get_corp_logo_colors_memo <- ynow_memoise(
  get_corp_logo_colors,
  "logo"
)

.drop_corp_logo_colors_cache_key <- function(stock_code, website = NULL) {
  tryCatch(
    memoise::drop_cache(.cached_get_corp_logo_colors_memo)(
      stock_code,
      website = website
    ),
    error = function(e) NULL
  )
  invisible(NULL)
}

#' Public logo-color fetch: memoised when non-empty; empty results are not kept.
#' Returns raw primary colors (length 0–2). Callers that need a dual-tone pair
#' (charts / KPI) should run `.ensure_logo_color_pair`; corp-name mono stays solid.
cached_get_corp_logo_colors <- function(stock_code, website = NULL) {
  cols <- tryCatch(
    .cached_get_corp_logo_colors_memo(stock_code, website = website),
    error = function(e) character(0)
  )
  cols <- tryCatch(.normalize_logo_hex(cols), error = function(e) character(0))
  if (!length(cols)) {
    .drop_corp_logo_colors_cache_key(stock_code, website = website)
  }
  cols
}

# Default Business Breakdown / series chart palette (YNow logo blues/greens + accents).
.YNOW_DEFAULT_CHART_PALETTE <- c(
  "#0C5484", "#1AA8B8", "#249C60", "#E8A838", "#8E6BB5", "#D96B5F"
)

.is_near_white_hex <- function(hex) {
  hex <- toupper(trimws(as.character(hex %||% "")[1]))
  if (!grepl("^#[0-9A-F]{6}$", hex)) return(FALSE)
  r <- strtoi(substr(hex, 2L, 3L), 16L)
  g <- strtoi(substr(hex, 4L, 5L), 16L)
  b <- strtoi(substr(hex, 6L, 7L), 16L)
  isTRUE(min(r, g, b, na.rm = TRUE) >= 235L)
}

.hex_to_rgb01 <- function(hex) {
  hex <- toupper(trimws(as.character(hex %||% "")[1]))
  if (!grepl("^#[0-9A-F]{6}$", hex)) return(c(0, 0, 0))
  c(
    strtoi(substr(hex, 2L, 3L), 16L) / 255,
    strtoi(substr(hex, 4L, 5L), 16L) / 255,
    strtoi(substr(hex, 6L, 7L), 16L) / 255
  )
}

.rgb01_to_hex <- function(rgb) {
  rgb <- as.numeric(rgb)
  if (length(rgb) < 3L || any(!is.finite(rgb))) return("#0C5484")
  r <- max(0, min(255, round(rgb[[1]] * 255)))
  g <- max(0, min(255, round(rgb[[2]] * 255)))
  b <- max(0, min(255, round(rgb[[3]] * 255)))
  sprintf("#%02X%02X%02X", r, g, b)
}

.rgb01_to_hsl <- function(rgb) {
  r <- rgb[[1]]; g <- rgb[[2]]; b <- rgb[[3]]
  mx <- max(r, g, b); mn <- min(r, g, b)
  l <- (mx + mn) / 2
  if (mx <= mn + 1e-9) return(c(0, 0, l))
  d <- mx - mn
  s <- if (l > 0.5) d / (2 - mx - mn) else d / (mx + mn)
  h <- if (mx == r) {
    ((g - b) / d) %% 6
  } else if (mx == g) {
    (b - r) / d + 2
  } else {
    (r - g) / d + 4
  }
  c((h * 60) %% 360, s, l)
}

.hsl_to_rgb01 <- function(h, s, l) {
  h <- ((as.numeric(h) %% 360) + 360) %% 360
  s <- max(0, min(1, as.numeric(s)))
  l <- max(0, min(1, as.numeric(l)))
  if (s <= 1e-9) return(c(l, l, l))
  q <- if (l < 0.5) l * (1 + s) else l + s - l * s
  p <- 2 * l - q
  hk <- h / 360
  t <- function(tc) {
    if (tc < 0) tc <- tc + 1
    if (tc > 1) tc <- tc - 1
    if (tc < 1 / 6) return(p + (q - p) * 6 * tc)
    if (tc < 1 / 2) return(q)
    if (tc < 2 / 3) return(p + (q - p) * (2 / 3 - tc) * 6)
    p
  }
  c(t(hk + 1 / 3), t(hk), t(hk - 1 / 3))
}

#' Relative luminance (sRGB) for contrast checks vs light/dark plot backgrounds.
.rel_luminance_hex <- function(hex) {
  rgb <- .hex_to_rgb01(hex)
  chan <- function(c) {
    if (c <= 0.03928) c / 12.92 else ((c + 0.055) / 1.055)^2.4
  }
  0.2126 * chan(rgb[[1]]) + 0.7152 * chan(rgb[[2]]) + 0.0722 * chan(rgb[[3]])
}

#' Keep chart fills readable on light plotly paper and still visible on dark chrome.
.chart_color_contrast_safe <- function(hex) {
  hex <- toupper(trimws(as.character(hex %||% "")[1]))
  if (!grepl("^#[0-9A-F]{6}$", hex)) return("#0C5484")
  L <- .rel_luminance_hex(hex)
  # Too light on white paper → darken; too near-black on dark chrome → lift slightly.
  if (isTRUE(L > 0.72)) {
    hsl <- .rgb01_to_hsl(.hex_to_rgb01(hex))
    return(.rgb01_to_hex(.hsl_to_rgb01(hsl[[1]], min(1, hsl[[2]] + 0.05), 0.42)))
  }
  if (isTRUE(L < 0.04)) {
    return("#2A2A2A")
  }
  hex
}

#' Expand logo brand colors into an n-slot plotly series palette.
#' Empty / unusable brand → `.YNOW_DEFAULT_CHART_PALETTE` (honest fallback).
#' @param brand_cols character vector of "#RRGGBB" (0–2 typical)
#' @param n integer length of returned palette (≥1)
#' @return character vector length n of "#RRGGBB"
brand_chart_palette <- function(brand_cols = NULL, n = 6L) {
  n <- suppressWarnings(as.integer(n)[1])
  if (!is.finite(n) || n < 1L) n <- 6L
  default <- .YNOW_DEFAULT_CHART_PALETTE
  cols <- .normalize_logo_hex(brand_cols)
  # Drop white pads / near-white washes — not useful as series fills.
  usable <- cols[!vapply(cols, .is_near_white_hex, logical(1))]
  if (!length(usable)) {
    return(toupper(rep_len(default, n)[seq_len(n)]))
  }
  seeds <- unique(vapply(usable, .chart_color_contrast_safe, character(1)))
  out <- character(0)
  for (s in seeds) {
    if (!s %in% out) out <- c(out, s)
  }
  # Generate siblings from the primary seed (hue steps + lightness) until n slots.
  primary <- seeds[[1]]
  hsl0 <- .rgb01_to_hsl(.hex_to_rgb01(primary))
  step <- 0L
  while (length(out) < n) {
    step <- step + 1L
    # Alternate hue rotation and lightness shifts so slices stay distinct.
    hue <- (hsl0[[1]] + step * 38) %% 360
    sat <- max(0.28, min(0.92, hsl0[[2]] * (if (step %% 2L) 0.92 else 1.05)))
    lit <- max(0.22, min(0.58, hsl0[[3]] + ((step %% 3L) - 1) * 0.08))
    cand <- .chart_color_contrast_safe(.rgb01_to_hex(.hsl_to_rgb01(hue, sat, lit)))
    if (!cand %in% out) out <- c(out, cand)
    # Safety: avoid infinite loop on pathological collisions.
    if (step > n * 8L) {
      need <- n - length(out)
      out <- c(out, toupper(rep_len(default, need)))
      break
    }
  }
  toupper(out[seq_len(n)])
}

# ==========================================
# 🌐 3. Summary（僅 yfinance，shinyapps 無 Chrome）
# ==========================================
get_summary_data <- function(stock_code) {
  .ynow_log(paste("🌐 正在讀取 Summary (yfinance):", stock_code))

  tryCatch({
    if (!isTRUE(.ensure_python_scraper()) ||
        !exists("get_summary_quote", envir = .py_scraper_env, inherits = FALSE, mode = "function")) {
      stop("get_summary_quote 未載入（請確認 deep_scraper.py / requirements.txt）")
    }
    res <- get_summary_quote(stock_code)

    # 新格式：Item / Value 純 list（reticulate 穩定）
    items <- res$Item
    values <- res$Value
    if (is.null(items) && !is.null(res$table)) {
      # 舊格式相容
      tbl <- res$table
      if (!is.data.frame(tbl)) tbl <- tryCatch(reticulate::py_to_r(tbl), error = function(e) NULL)
      if (is.data.frame(tbl) && nrow(tbl) > 0) {
        items <- tbl$Item
        values <- tbl$Value
      }
    }

    items <- as.character(unlist(items, use.names = FALSE))
    values <- as.character(unlist(values, use.names = FALSE))
    if (length(items) == 0) stop("yfinance 回傳空的 summary 表")

    tbl <- data.frame(Item = items, Value = values, stringsAsFactors = FALSE)
    cname <- res$company_name
    if (is.null(cname) || length(cname) < 1 || is.na(cname) || !nzchar(as.character(cname))) {
      cname <- stock_code
    }
    attr(tbl, "company_name") <- as.character(cname)[1]
    attr(tbl, "company_profile") <- res$profile
    q_ccy <- tryCatch(as.character(res$currency %||% "")[1], error = function(e) "")
    f_ccy <- tryCatch(as.character(res$financialCurrency %||% "")[1], error = function(e) "")
    if (!nzchar(q_ccy) || identical(q_ccy, "NA")) {
      q_ccy <- if (grepl("\\.(TW|TWO)$", stock_code, ignore.case = TRUE)) "TWD" else "USD"
    }
    # Missing financialCurrency: keep NA for non-.TW (refuse silent quote copy).
    if (!nzchar(f_ccy) || identical(f_ccy, "NA")) {
      f_ccy <- if (grepl("\\.(TW|TWO)$", stock_code, ignore.case = TRUE)) "TWD" else NA_character_
    }
    attr(tbl, "currency") <- toupper(q_ccy)
    attr(tbl, "financialCurrency") <- if (is.na(f_ccy) || !nzchar(f_ccy)) {
      NA_character_
    } else {
      toupper(f_ccy)
    }
    .ynow_log(
      "✅ Summary OK rows=", nrow(tbl),
      " name=", attr(tbl, "company_name"),
      " ccy=", attr(tbl, "currency"), "/", attr(tbl, "financialCurrency")
    )
    tbl
  }, error = function(e) {
    .ynow_log("⚠️ Summary yfinance 失敗: ", e$message)
    .empty_summary(stock_code)
  })
}

# FAST: live quote / market cap / last price (≤15m) — never park on slow statement cache
.cached_get_summary_data_valid <- ynow_memoise(function(stock_code) {
  result <- get_summary_data(stock_code)
  if (!is.data.frame(result) || nrow(result) < 1L) stop("Summary unavailable", call. = FALSE)
  result
}, "quote")
cached_get_summary_data <- function(stock_code) {
  tryCatch(.cached_get_summary_data_valid(stock_code),
           error = function(e) .empty_summary(stock_code))
}

# ==========================================
# 💱 USD/TWD 即期匯率
# ==========================================
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
}

#' Yahoo chart API spot (TWD per 1 USD). Used when yfinance is rate-limited.
#' Never invents a rate — returns NA_real_ when chart / parse fails.
.usd_twd_from_yahoo_chart <- function() {
  if (!requireNamespace("httr", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    return(NA_real_)
  }
  if (exists(".ynow_yahoo_gate_acquire", mode = "function")) {
    tryCatch(.ynow_yahoo_gate_acquire(timeout_sec = 10), error = function(e) NULL)
  }
  ua <- httr::user_agent(
    "Mozilla/5.0 (compatible; YNowFX/1.0; +https://github.com/lawrencekuo1118/theYNowApp)"
  )
  for (host in c(
    "https://query1.finance.yahoo.com",
    "https://query2.finance.yahoo.com"
  )) {
    for (sym in c("TWD=X", "USDTWD=X")) {
      enc <- utils::URLencode(sym, reserved = TRUE)
      url <- sprintf("%s/v8/finance/chart/%s?range=5d&interval=1d", host, enc)
      resp <- tryCatch(
        httr::GET(url, ua, httr::timeout(15)),
        error = function(e) NULL
      )
      if (is.null(resp) || httr::status_code(resp) != 200L) next
      body <- tryCatch(
        httr::content(resp, as = "text", encoding = "UTF-8"),
        error = function(e) ""
      )
      if (!nzchar(body %||% "")) next
      j <- tryCatch(
        jsonlite::fromJSON(body, simplifyVector = FALSE),
        error = function(e) NULL
      )
      res <- tryCatch(j$chart$result[[1]], error = function(e) NULL)
      if (is.null(res)) next
      meta <- res$meta %||% list()
      for (key in c("regularMarketPrice", "chartPreviousClose", "previousClose")) {
        px <- suppressWarnings(as.numeric(meta[[key]])[1])
        if (is.finite(px) && px > 0) return(px)
      }
      closes <- tryCatch(
        unlist(res$indicators$quote[[1]]$close, use.names = FALSE),
        error = function(e) NULL
      )
      if (!is.null(closes) && length(closes)) {
        nums <- suppressWarnings(as.numeric(closes))
        nums <- nums[is.finite(nums) & nums > 0]
        if (length(nums)) return(nums[[length(nums)]])
      }
    }
  }
  NA_real_
}

#' Live USD→TWD spot. Prefer Python yfinance (+ chart fallback); then R chart API.
#' Raises on total failure so memoise does not cache a failed NA for the fast TTL.
get_usd_twd_fx <- function() {
  px <- NA_real_
  tryCatch({
    if (isTRUE(.ensure_python_scraper()) &&
        exists("get_usd_twd_rate", envir = .py_scraper_env, inherits = FALSE, mode = "function")) {
      px <- suppressWarnings(as.numeric(.py_scraper_env$get_usd_twd_rate())[1])
    }
  }, error = function(e) {
    .ynow_log("⚠️ get_usd_twd_fx python: ", e$message)
    NA_real_
  })
  if (is.finite(px) && px > 0) return(px)

  px2 <- tryCatch(.usd_twd_from_yahoo_chart(), error = function(e) {
    .ynow_log("⚠️ get_usd_twd_fx chart: ", e$message)
    NA_real_
  })
  if (is.finite(px2) && px2 > 0) return(px2)

  stop("USD/TWD FX unavailable")
}

# FAST: FX — successes only (failures raise → not memoised)
cached_get_usd_twd_fx <- ynow_memoise(get_usd_twd_fx, "fx")

# ==========================================
# 🇺🇸／🇹🇼 4. 無風險利率 Rf（US: Yahoo ^TNX；TW: TPEx Curve 10Y）
# ==========================================
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
}
# Last successful *live* Rf by market (not the documented fixed fallback).
.rf_live_last <- new.env(parent = emptyenv())

.rf_market_mode <- function(market = NULL) {
  if (!is.null(market)) {
    if (exists("normalize_market_mode", mode = "function")) {
      return(normalize_market_mode(market))
    }
    return("US")
  }
  if (exists("get_market_mode", mode = "function")) get_market_mode() else "US"
}

.rf_profile_bits <- function(mode) {
  if (exists("market_profile", mode = "function")) {
    market_profile(mode)
  } else {
    list(
      rf_fallback = if (identical(mode, "TW")) 1.8 else 5.0,
      rf_label_zh = if (identical(mode, "TW")) "台灣 10 年期公債（TPEx）" else "美國 10 年期公債（^TNX）",
      rf_label_en = if (identical(mode, "TW")) "Taiwan 10-year government bond (TPEx)" else "US 10-year Treasury (^TNX)",
      rf_symbol = if (identical(mode, "TW")) "TPEX_CURVE_10Y" else "^TNX"
    )
  }
}

.rf_documented_fallback <- function(mode, prof = NULL) {
  prof <- prof %||% .rf_profile_bits(mode)
  fb <- suppressWarnings(as.numeric(prof$rf_fallback %||% NA_real_)[1])
  if (!is.finite(fb) || fb <= 0) fb <- if (identical(mode, "TW")) 1.8 else 5.0
  fb
}

#' Live Rf（失敗則 throw；不回傳固定 fallback）。
#' US: Yahoo ^TNX；TW: 櫃買 TPEx 公債殖利率曲線 10 年期。
.fetch_risk_free_rate_live <- function(mode = "US") {
  mode <- .rf_market_mode(mode)
  if (!isTRUE(.ensure_python_scraper())) {
    stop("Python scraper unavailable for Rf")
  }
  if (!exists("get_risk_free_rate_yf", envir = .py_scraper_env, inherits = FALSE, mode = "function") &&
      !exists("get_risk_free_rate_yf", mode = "function")) {
    stop("get_risk_free_rate_yf 未載入")
  }
  rf <- as.numeric(get_risk_free_rate_yf(mode))
  if (is.na(rf) || !is.finite(rf) || rf <= 0) stop("invalid rf")
  rf
}

# FAST: live Rf — short TTL so CAPM Ke / terminal g track market (not stale hour-old yields)
.cached_fetch_rf_live_us <- ynow_memoise(
  function() .fetch_risk_free_rate_live("US"),
  "rf"
)
.cached_fetch_rf_live_tw <- ynow_memoise(
  function() .fetch_risk_free_rate_live("TW"),
  "rf"
)

#' Resolve Rf with explicit source for Macro／CAPM UI.
#' @return list(rf_pct, source, label, symbol, is_fallback)
#'   source: "live" | "last_known" | "fallback"
get_risk_free_rate_detail <- function(market = NULL) {
  mode <- .rf_market_mode(market)
  prof <- .rf_profile_bits(mode)
  label <- as.character(prof$rf_label_zh %||% "Rf")[1]
  symbol <- as.character(prof$rf_symbol %||% "")[1]
  fb <- .rf_documented_fallback(mode, prof)

  .ynow_log(paste0("🔍 正在抓取 Rf（", label, "）via ", symbol, "..."))

  live <- tryCatch({
    r <- if (identical(mode, "TW")) {
      .cached_fetch_rf_live_tw()
    } else {
      .cached_fetch_rf_live_us()
    }
    suppressWarnings(as.numeric(r)[1])
  }, error = function(e) {
    .ynow_log("⚠️ Rf 即時抓取失敗: ", e$message)
    NA_real_
  })

  if (is.finite(live) && live > 0) {
    .rf_live_last[[mode]] <- list(rf = live, at = Sys.time())
    rf_rounded <- round(live, 2)
    .ynow_log(paste("✅ Rf (live):", live, "% →", sprintf("%.2f", rf_rounded), "%"))
    return(list(
      rf_pct = rf_rounded,
      source = "live",
      label = label,
      symbol = symbol,
      is_fallback = FALSE
    ))
  }

  prev <- .rf_live_last[[mode]]
  if (is.list(prev)) {
    prev_rf <- suppressWarnings(as.numeric(prev$rf)[1])
    if (is.finite(prev_rf) && prev_rf > 0) {
      .ynow_log(paste("ℹ️ Rf 使用最近一次成功抓取值:", prev_rf, "%"))
      return(list(
        rf_pct = round(prev_rf, 2),
        source = "last_known",
        label = label,
        symbol = symbol,
        is_fallback = FALSE
      ))
    }
  }

  .ynow_log("⚠️ Rf 無即時／快取，套用工程 fallback ", fb, "%（非即時公債殖利率）")
  list(
    rf_pct = round(fb, 2),
    source = "fallback",
    label = label,
    symbol = symbol,
    is_fallback = TRUE
  )
}

get_risk_free_rate <- function(market = NULL) {
  get_risk_free_rate_detail(market)$rf_pct
}

cached_get_risk_free_rate <- function(market = NULL) {
  get_risk_free_rate_detail(market)$rf_pct
}

cached_get_risk_free_rate_detail <- function(market = NULL) {
  get_risk_free_rate_detail(market)
}

# ==========================================
# 🔎 5. Ticker 下拉預選／即時搜尋
# ==========================================
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
}

TICKER_PRESETS_US <- c(
  "AMZN — Amazon.com" = "AMZN",
  "AAPL — Apple" = "AAPL",
  "MSFT — Microsoft" = "MSFT",
  "GOOGL — Alphabet" = "GOOGL",
  "META — Meta Platforms" = "META",
  "NVDA — NVIDIA" = "NVDA",
  "TSLA — Tesla" = "TSLA",
  "BRK-B — Berkshire Hathaway" = "BRK-B",
  "JPM — JPMorgan Chase" = "JPM",
  "V — Visa" = "V",
  "JNJ — Johnson & Johnson" = "JNJ",
  "XOM — Exxon Mobil" = "XOM",
  "UNH — UnitedHealth" = "UNH",
  "LLY — Eli Lilly" = "LLY",
  "KO — Coca-Cola" = "KO",
  "AVGO — Broadcom" = "AVGO",
  "TSM — Taiwan Semiconductor (ADR)" = "TSM",
  "SPY — S&P 500 ETF" = "SPY",
  "QQQ — Nasdaq 100 ETF" = "QQQ"
)

TICKER_PRESETS_TW <- c(
  "2330 — 台積電" = "2330.TW",
  "2317 — 鴻海" = "2317.TW",
  "2454 — 聯發科" = "2454.TW",
  "2308 — 台達電" = "2308.TW",
  "2382 — 廣達" = "2382.TW",
  "2303 — 聯電" = "2303.TW",
  "2881 — 富邦金" = "2881.TW",
  "2882 — 國泰金" = "2882.TW",
  "2891 — 中信金" = "2891.TW",
  "2412 — 中華電" = "2412.TW",
  "1301 — 台塑" = "1301.TW",
  "2002 — 中鋼" = "2002.TW",
  "0050 — 元大台灣50" = "0050.TW"
)

TICKER_PRESETS_TW_EN <- c(
  "2330 — TSMC" = "2330.TW",
  "2317 — Hon Hai" = "2317.TW",
  "2454 — MediaTek" = "2454.TW",
  "2308 — Delta Electronics" = "2308.TW",
  "2382 — Quanta" = "2382.TW",
  "2303 — UMC" = "2303.TW",
  "2881 — Fubon Financial" = "2881.TW",
  "2882 — Cathay Financial" = "2882.TW",
  "2891 — CTBC Financial" = "2891.TW",
  "2412 — Chunghwa Telecom" = "2412.TW",
  "1301 — Formosa Plastics" = "1301.TW",
  "2002 — China Steel" = "2002.TW",
  "0050 — Yuanta Taiwan 50" = "0050.TW"
)

# 向後相容：合併預設（搜尋仍可用）
TICKER_PRESETS <- c(TICKER_PRESETS_US, TICKER_PRESETS_TW)

ticker_presets_for_market <- function(mode = NULL, locale = NULL) {
  mode <- if (!is.null(mode)) {
    if (exists("normalize_market_mode", mode = "function")) normalize_market_mode(mode) else "US"
  } else if (exists("get_market_mode", mode = "function")) {
    get_market_mode()
  } else {
    "US"
  }
  loc <- if (!is.null(locale) && exists("normalize_ui_locale", mode = "function")) {
    normalize_ui_locale(locale)
  } else if (!is.null(locale)) {
    as.character(locale)[1]
  } else {
    "zh-TW"
  }
  if (identical(mode, "TW")) {
    if (identical(loc, "en") && exists("TICKER_PRESETS_TW_EN")) TICKER_PRESETS_TW_EN else TICKER_PRESETS_TW
  } else {
    TICKER_PRESETS_US
  }
}

#' 建議列標籤：TW 顯示乾淨代號；US 維持原 label
.format_suggest_label <- function(sym, lab, mode) {
  sym <- as.character(sym %||% "")[1]
  lab <- trimws(as.character(lab %||% "")[1])
  if (identical(mode, "TW") && exists("display_ticker_for_market", mode = "function")) {
    disp <- display_ticker_for_market(sym, "TW")
    # 剝除 label 開頭的 Yahoo 後綴代號
    extra <- lab
    esc_sym <- gsub("([.\\^$|()\\[\\]{}*+?\\\\])", "\\\\\\1", sym, perl = TRUE)
    esc_disp <- gsub("([.\\^$|()\\[\\]{}*+?\\\\])", "\\\\\\1", disp, perl = TRUE)
    extra <- sub(paste0("^", esc_sym, "(\\s|[—\\-–])+"), "", extra, perl = TRUE)
    extra <- sub(paste0("^", esc_disp, "(\\s|[—\\-–])+"), "", extra, perl = TRUE)
    extra <- sub("\\.(TW|TWO)\\s*[—\\-–]\\s*", "", extra, ignore.case = TRUE, perl = TRUE)
    extra <- trimws(extra)
    if (nzchar(extra) && !identical(toupper(extra), toupper(sym)) &&
        !identical(toupper(extra), toupper(disp))) {
      return(paste0(disp, " — ", extra))
    }
    return(disp)
  }
  if (nzchar(lab)) lab else sym
}

# Shared settle window for search boxes → network / heavy re-render.
# Client typeahead uses this; server observers coalesce with a short follow-up.
YNOW_SEARCH_DEBOUNCE_MS <- 300L
YNOW_SEARCH_DEBOUNCE_COALESCE_MS <- 50L

#' Yahoo／yfinance typeahead → named character vector (label = display, value = fetch symbol)
#'
#' On remote failure, still returns local/universe hits when possible and sets
#' `attr(result, "typeahead_network_error") <- TRUE` so the UI can show a soft
#' error without wiping suggestions (no flicker).
search_ticker_choices <- function(query, max_results = 12L, market = NULL, locale = NULL) {
  mode <- if (!is.null(market)) {
    if (exists("normalize_market_mode", mode = "function")) normalize_market_mode(market) else "US"
  } else if (exists("get_market_mode", mode = "function")) {
    get_market_mode()
  } else {
    "US"
  }
  presets <- ticker_presets_for_market(mode, locale = locale)
  query <- trimws(as.character(query %||% ""))
  if (!nzchar(query)) return(presets)
  if (identical(mode, "TW") && grepl("^[0-9]{4,6}[A-Za-z]?-(TW|TWO)$", query, ignore.case = TRUE)) {
    query <- normalize_tw_ticker_alias(query)
  }

  max_results <- max(1L, as.integer(max_results)[1])
  typeahead_network_error <- FALSE
  py_hits <- tryCatch({
    if (!exists("search_tickers", mode = "function")) {
      NULL
    } else {
      search_tickers(query, as.integer(max_results))
    }
  }, error = function(e) {
    typeahead_network_error <<- TRUE
    .ynow_log("⚠️ search_tickers: ", e$message)
    NULL
  })

  out <- character(0)
  if (!is.null(py_hits) && length(py_hits) > 0) {
    if (is.data.frame(py_hits)) {
      syms <- as.character(py_hits$symbol)
      labs <- as.character(py_hits$label)
      exch <- if ("exchDisp" %in% names(py_hits)) as.character(py_hits$exchDisp) else
        if ("exchange" %in% names(py_hits)) as.character(py_hits$exchange) else
          rep("", length(syms))
    } else {
      syms <- vapply(py_hits, function(x) {
        as.character(x[["symbol"]] %||% NA_character_)
      }, character(1))
      labs <- vapply(py_hits, function(x) {
        as.character(x[["label"]] %||% x[["symbol"]] %||% NA_character_)
      }, character(1))
      exch <- vapply(py_hits, function(x) {
        as.character(x[["exchDisp"]] %||% x[["exchange"]] %||% "")
      }, character(1))
    }
    ok <- !is.na(syms) & nzchar(syms)
    syms <- syms[ok]; labs <- labs[ok]; exch <- exch[ok]
    if (identical(mode, "TW")) {
      keep <- grepl("\\.(TW|TWO)$", syms, ignore.case = TRUE) |
        grepl("TAI|TWO|Taiwan|TWSE|TPEx|OTC", exch, ignore.case = TRUE)
      bare <- grepl("^[0-9]{4,6}[A-Z]?$", syms) & !keep
      if (any(bare)) {
        syms[bare] <- vapply(syms[bare], function(s) {
          if (exists("normalize_ticker_for_market", mode = "function")) {
            normalize_ticker_for_market(s, "TW")
          } else {
            paste0(s, ".TW")
          }
        }, character(1))
        keep[bare] <- TRUE
      }
      if (exists("normalize_ticker_for_market", mode = "function")) {
        tw_idx <- grepl("\\.(TW|TWO)$", syms, ignore.case = TRUE)
        if (any(tw_idx)) {
          syms[tw_idx] <- vapply(syms[tw_idx], function(s) {
            normalize_ticker_for_market(s, "TW")
          }, character(1))
        }
      }
      syms <- syms[keep]; labs <- labs[keep]
    } else {
      # 美股：納入 Nasdaq + NYSE 主要上市；排除台股後綴、海外交易所後綴、期貨／外匯
      drop <- grepl("\\.(TW|TWO)$", syms, ignore.case = TRUE) |
        grepl(
          "\\.(TO|V|L|DE|PA|HK|T|AX|SS|SZ|KS|KQ|BO|NS|SA|MX|NE|F|SW|MI|AS|BR|HE|ST|CO|OL|IC|LS|AT)$",
          syms,
          ignore.case = TRUE
        ) |
        grepl("=F$|=X$", syms) |
        grepl("^\\^", syms)
      keep <- !drop
      if (length(exch) == length(syms) && exists("is_us_primary_listing_exchange", mode = "function")) {
        has_ex <- nzchar(trimws(as.character(exch)))
        us_ex <- vapply(
          exch,
          function(e) isTRUE(is_us_primary_listing_exchange(e)),
          logical(1)
        )
        # 有交易所碼時必須是 Nasdaq／NYSE；無碼時僅靠符號過濾（保留 AAPL、BRK-B）
        keep <- keep & (!has_ex | us_ex)
      }
      syms <- syms[keep]
      labs <- labs[keep]
      if (length(exch) == length(keep)) exch <- exch[keep]
    }
    if (length(syms)) {
      labs <- vapply(seq_along(syms), function(i) {
        .format_suggest_label(syms[[i]], labs[[i]], mode)
      }, character(1))
      out <- stats::setNames(syms, labs)
      out <- out[!duplicated(out)]
    }
  }

  # Local preset filter (ticker or company label)
  # 注意：不可用 && 接 vector grepl（R ≥ 4.3 會直接錯誤，建議列整段失敗）
  q_up <- toupper(query)
  preset_keep <- grepl(q_up, toupper(presets), fixed = TRUE) |
    grepl(q_up, toupper(names(presets)), fixed = TRUE)
  if (identical(mode, "TW")) {
    preset_keep <- preset_keep | grepl(query, names(presets), fixed = TRUE)
  }
  local_hits <- presets[preset_keep]

  # TW：CJK／公司名／純數字 → 上市／上櫃／興櫃宇宙（Yahoo typeahead 常對中文弱）
  # US：公司名／代號 → 美股主要上市宇宙（離線命中 Nasdaq／NYSE）
  cjk_hits <- character(0)
  if (identical(mode, "TW") && exists("search_tw_universe_by_name", mode = "function")) {
    cjk_hits <- tryCatch(
      search_tw_universe_by_name(query, max_results = max_results),
      error = function(e) character(0)
    )
  }
  us_uni_hits <- character(0)
  if (identical(mode, "US") && exists("search_us_universe_by_name", mode = "function")) {
    us_uni_hits <- tryCatch(
      search_us_universe_by_name(query, max_results = max_results),
      error = function(e) character(0)
    )
  }
  # US + clear 4-digit TW code (e.g. 1723): Yahoo often returns Tokyo/HK/mutual-fund
  # noise and the US filter drops .TW — surface the official TW listing first so
  # typeahead is not empty / wrong before Search auto-switches market.
  tw_digit_hits <- character(0)
  if (identical(mode, "US") &&
      exists("looks_like_tw_stock_code", mode = "function") &&
      isTRUE(looks_like_tw_stock_code(query)) &&
      exists("search_tw_universe_by_name", mode = "function")) {
    tw_digit_hits <- tryCatch(
      search_tw_universe_by_name(query, max_results = max_results),
      error = function(e) character(0)
    )
  }

  merge_named <- function(...) {
    parts <- list(...)
    acc <- character(0)
    for (p in parts) {
      if (is.null(p) || !length(p)) next
      extra <- p[!(unname(p) %in% unname(acc))]
      acc <- c(acc, extra)
    }
    if (length(acc) > max_results) acc <- acc[seq_len(max_results)]
    acc
  }

  # Prefer: 宇宙（中文或純數字代號）→ Yahoo → presets；其餘 Yahoo 優先
  tw_prefer_universe <- identical(mode, "TW") && (
    (exists("query_has_cjk", mode = "function") && isTRUE(query_has_cjk(query))) ||
      grepl("^[0-9]{4,6}[A-Za-z]?$", gsub("\\s+", "", query))
  )
  if (isTRUE(tw_prefer_universe)) {
    merged <- merge_named(cjk_hits, out, local_hits)
  } else if (identical(mode, "US")) {
    if (length(tw_digit_hits)) {
      merged <- merge_named(tw_digit_hits, out, us_uni_hits, local_hits)
    } else {
      merged <- merge_named(out, us_uni_hits, local_hits)
    }
  } else {
    merged <- merge_named(out, cjk_hits, local_hits)
  }

  # Exact ticker match first (AAPL before AAPU/AAPD leveraged ETFs; 2330 before peers).
  if (length(merged)) {
    q_sym <- if (exists("normalize_ticker_for_market", mode = "function")) {
      tryCatch(normalize_ticker_for_market(query, mode), error = function(e) toupper(query))
    } else {
      toupper(gsub("\\s+", "", query))
    }
    q_sym <- toupper(trimws(as.character(q_sym %||% "")[1]))
    q_bare <- sub("\\.(TW|TWO)$", "", q_sym, ignore.case = TRUE)
    vals <- toupper(unname(merged))
    bare_vals <- sub("\\.(TW|TWO)$", "", vals, ignore.case = TRUE)
    exact_idx <- which(vals == q_sym | bare_vals == q_bare)
    if (length(exact_idx)) {
      merged <- c(merged[exact_idx], merged[-exact_idx])
      merged <- merged[!duplicated(unname(merged))]
    }
  }

  loc_sug <- if (!is.null(locale) && exists("normalize_ui_locale", mode = "function")) {
    normalize_ui_locale(locale)
  } else if (!is.null(locale)) {
    as.character(locale)[1]
  } else {
    "zh-TW"
  }
  if (identical(loc_sug, "en") && length(merged)) {
    labs_en <- names(merged)
    vals_en <- unname(merged)
    for (i in seq_along(labs_en)) {
      lab_i <- as.character(labs_en[[i]] %||% "")[1]
      if (!grepl("[\u4e00-\u9fff]", lab_i, perl = TRUE)) next
      sym_i <- as.character(vals_en[[i]])[1]
      en_lab <- ""
      if (exists("TICKER_PRESETS_TW_EN", inherits = TRUE)) {
        hit <- names(TICKER_PRESETS_TW_EN)[unname(TICKER_PRESETS_TW_EN) == sym_i]
        if (length(hit) && nzchar(hit[[1]])) en_lab <- hit[[1]]
      }
      if (!nzchar(en_lab)) {
        en_lab <- if (exists("display_ticker_for_market", mode = "function")) {
          display_ticker_for_market(sym_i, mode)
        } else {
          sym_i
        }
      }
      labs_en[[i]] <- en_lab
    }
    merged <- stats::setNames(vals_en, labs_en)
  }

  .with_typeahead_err <- function(x) {
    if (isTRUE(typeahead_network_error)) {
      attr(x, "typeahead_network_error") <- TRUE
    }
    x
  }

  if (!length(merged)) {
    q_norm <- if (exists("normalize_ticker_for_market", mode = "function")) {
      normalize_ticker_for_market(query, mode)
    } else {
      toupper(query)
    }
    if (is.na(q_norm) || !nzchar(q_norm)) {
      return(.with_typeahead_err(character(0)))
    }
    lab <- if (exists("display_ticker_for_market", mode = "function")) {
      display_ticker_for_market(q_norm, mode)
    } else {
      q_norm
    }
    return(.with_typeahead_err(stats::setNames(q_norm, lab)))
  }

  # 再整理 TW 標籤為乾淨代號
  if (identical(mode, "TW")) {
    labs2 <- vapply(seq_along(merged), function(i) {
      .format_suggest_label(unname(merged)[[i]], names(merged)[[i]], mode)
    }, character(1))
    merged <- stats::setNames(unname(merged), labs2)
  }
  .with_typeahead_err(merged)
}

#' Yahoo β / D/E inputs for unlevered & bottom-up industry beta
fetch_beta_unlever_inputs <- function(ticker) {
  tk <- toupper(trimws(as.character(ticker %||% "")[1]))
  if (!nzchar(tk)) return(NULL)
  if (!exists("get_beta_unlever_inputs", mode = "function")) {
    .ynow_log("⚠️ get_beta_unlever_inputs 未載入")
    return(NULL)
  }
  tryCatch(get_beta_unlever_inputs(tk), error = function(e) {
    .ynow_log("⚠️ fetch_beta_unlever_inputs(", tk, "): ", e$message)
    NULL
  })
}

#' Batch peer fetch (list of dicts from Python)
fetch_beta_unlever_inputs_batch <- function(tickers) {
  tks <- unique(toupper(trimws(as.character(tickers %||% character(0)))))
  tks <- tks[nzchar(tks)]
  if (length(tks) == 0) return(list())
  if (!exists("get_beta_unlever_inputs_batch", mode = "function")) {
    return(lapply(tks, fetch_beta_unlever_inputs))
  }
  tryCatch(get_beta_unlever_inputs_batch(tks), error = function(e) {
    .ynow_log("⚠️ fetch_beta_unlever_inputs_batch: ", e$message)
    lapply(tks, fetch_beta_unlever_inputs)
  })
}

# ==========================================
# 財報附註 (SEC EDGAR)：年報／季報附註與重大訊息（僅美股）
# ==========================================
#' 抓取美股最新年報（10-K／20-F／40-F）、季報（10-Q）或重大訊息（8-K／6-K）。
#' 年報請求會自動 fallback 到外國發行人的 20-F／40-F；
#' 重大訊息請求（form=8-K）會自動 fallback 到 6-K。
#' 回傳 list：ok/error/company/form/filing_date/report_date/accession/
#' primary_doc_url 與平行向量 short_names/urls/important/char_counts/
#' excerpts/full_texts。
fetch_sec_report_notes <- function(ticker, form = "10-K", max_chars = 1500L) {
  tk <- toupper(trimws(as.character(ticker %||% "")[1]))
  form <- toupper(trimws(as.character(form %||% "10-K")[1]))
  if (!form %in% c("10-K", "10-Q", "20-F", "40-F", "8-K", "6-K")) form <- "10-K"
  empty <- list(
    ok = FALSE, error = "", company = tk, form = form,
    filing_date = "", report_date = "", accession = "", primary_doc_url = "",
    short_names = character(0), urls = character(0), important = logical(0),
    char_counts = integer(0), excerpts = character(0), full_texts = character(0),
    summaries = list(), segment_tables_json = "[]"
  )
  if (!nzchar(tk)) {
    empty$error <- "請輸入美股代號"
    return(empty)
  }
  if (!isTRUE(.ensure_python_scraper()) || !exists("sec_report_notes", mode = "function")) {
    empty$error <- "sec_report_notes 未載入（Python / reticulate 失敗）"
    return(empty)
  }
  tryCatch({
    res <- sec_report_notes(tk, form, as.integer(max_chars))
    if (is.null(res)) return(empty)
    res
  }, error = function(e) {
    .ynow_log("⚠️ fetch_sec_report_notes(", tk, " ", form, "): ", e$message)
    empty$error <- e$message
    empty
  })
}

cached_fetch_sec_report_notes <- ynow_memoise(
  fetch_sec_report_notes, "sec"
)

# Lab Search: segment / revenue-disaggregation notes only, wall-clock budget.
# Full 10-K/20-F note download blocks the Shiny loop and forces iOS "Reload".
fetch_sec_segment_notes <- function(ticker, form = "10-K", max_chars = 1500L,
                                    max_seconds = 18) {
  tk <- toupper(trimws(as.character(ticker %||% "")[1]))
  form <- toupper(trimws(as.character(form %||% "10-K")[1]))
  if (!form %in% c("10-K", "10-Q", "20-F", "40-F", "8-K", "6-K")) form <- "10-K"
  empty <- list(
    ok = FALSE, error = "", company = tk, form = form,
    filing_date = "", report_date = "", accession = "", primary_doc_url = "",
    short_names = character(0), urls = character(0), important = logical(0),
    char_counts = integer(0), excerpts = character(0), full_texts = character(0),
    summaries = list(), segment_tables_json = "[]"
  )
  if (!nzchar(tk)) {
    empty$error <- "請輸入美股代號"
    return(empty)
  }
  if (!isTRUE(.ensure_python_scraper()) || !exists("sec_report_notes", mode = "function")) {
    empty$error <- "sec_report_notes 未載入（Python / reticulate 失敗）"
    return(empty)
  }
  budget <- suppressWarnings(as.numeric(max_seconds)[1])
  if (!is.finite(budget) || budget <= 0) budget <- 18
  tryCatch({
    res <- sec_report_notes(
      tk, form, as.integer(max_chars),
      note_filter = "segment",
      max_seconds = budget
    )
    if (is.null(res)) return(empty)
    res
  }, error = function(e) {
    .ynow_log("⚠️ fetch_sec_segment_notes(", tk, " ", form, "): ", e$message)
    empty$error <- e$message
    empty
  })
}

cached_fetch_sec_segment_notes <- ynow_memoise(
  fetch_sec_segment_notes, "sec"
)
