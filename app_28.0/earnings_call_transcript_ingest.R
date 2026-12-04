# ==========================================
# Earnings-call / 法說會 transcript ingest (stable path)
# ==========================================
# Traditional Financial Narrative Phase 1: deterministic source resolution +
# slow-disk cache. Wraps US/TW product fetchers; does not invent amounts.
# Prefer licensed / official / robots-safe public sources; document fallbacks.
# Stub: YNOW_EC_TRANSCRIPT_STUB=1 (offline tests; no network).

.YNOW_EC_TRANSCRIPT_PLAN_VERSION <- "2"

.ynow_ec_ti_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_ec_ti_stub_on <- function() {
  flag <- tolower(trimws(Sys.getenv("YNOW_EC_TRANSCRIPT_STUB", unset = "0")))
  flag %in% c("1", "true", "yes", "on")
}

#' Detect market for transcript ingest (US vs TW).
ynow_ec_transcript_market <- function(ticker) {
  tk <- toupper(trimws(.ynow_ec_ti_chr(ticker)))
  if (!nzchar(tk)) return("")
  if (grepl("\\.(TW|TWO)$", tk) || grepl("^[0-9]{4}[A-Z]?$", tk)) "TW" else "US"
}

#' Ranked source plan (legal / durability notes). Offline-safe; no network.
#' @return data.frame with columns: market, rank, source_id, automation,
#'   credibility, tos_class, legal_note, fallback_note
ynow_ec_transcript_source_plan <- function(market = c("US", "TW")) {
  market <- toupper(as.character(market)[1])
  if (!market %in% c("US", "TW")) market <- "US"
  if (identical(market, "US")) {
    return(data.frame(
      market = "US",
      rank = 1:5,
      source_id = c(
        "licensed_api", "sec_8k", "company_ir", "ir_pdf_html", "seeking_alpha_html"
      ),
      automation = c("api", "api", "human_outbound", "robots_allow", "last_resort_scrape"),
      credibility = c("management", "filing", "management", "management", "last_resort"),
      tos_class = c("licensed", "official_public", "human_outbound", "robots_allow", "last_resort"),
      legal_note = c(
        "Licensed FMP / transcript API via env key only; never commit secrets.",
        "SEC EDGAR public filings (fair-use User-Agent required by SEC).",
        "Company IR pages vary; ToS often block bots — human outbound only.",
        "Allow-listed IR PDF/HTML only, after robots + ToS. Not a generic scraper.",
        "Third-party HTML; rate-limited; off with YNOW_SA_SCRAPE=0."
      ),
      fallback_note = c(
        "Skip when no YNOW_FMP_API_KEY / FMP_API_KEY / YNOW_TRANSCRIPT_API_KEY.",
        "May be an 8-K cover (Item 2.02 / Exhibit 99); not always full Q&A.",
        "Meta link only (Google IR query). Stays human outbound when IR fetch is blocked.",
        "Known URL + host allow-list + robots. Else human outbound; 8-K cover may remain.",
        "Used only when preferred paths empty / unusable."
      ),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    market = "TW",
    rank = 1:6,
    source_id = c(
      "fugle_earnings_memo",
      "finmoconf_presentation_pdf",
      "mops_str_direct",
      "company_ir_tw",
      "alphamemo_index",
      "seeking_alpha_html"
    ),
    automation = c(
      "scrape_allow", "scrape_allow", "official_public",
      "human_outbound", "human_outbound", "last_resort_scrape"
    ),
    credibility = c("estimate", "estimate", "estimate", "management", "estimate", "last_resort"),
    tos_class = c(
      "robots_allow", "robots_allow", "official_public",
      "human_outbound", "human_outbound", "last_resort"
    ),
    legal_note = c(
      "Fugle blog robots Allow / (Disallow /api/, /search).",
      "FinmoConf robots Allow /; Disallow /api/ — never call /api/. PDF often MOPS STR.",
      "Direct doc.twse / mopsov /nas/STR/ only when the URL is already known.",
      "Company IR / 法說頁 ToS vary — human outbound only.",
      "AlphaMemo Terms + robots forbid automated free-transcript harvest.",
      "Third-party HTML; rate-limited; off with YNOW_SA_SCRAPE=0."
    ),
    fallback_note = c(
      "Memo / ASR summary — not full official 法說 transcript.",
      "TW 法說 often PDF/IR only; zh preferred then en.",
      "Used when FinmoConf discovery misses but a catalog/known STR URL exists.",
      "Human outbound IR link. Not an automated scrape.",
      "Human outbound index / Google site query only.",
      "Used only when Fugle + FinmoConf + known STR are empty."
    ),
    stringsAsFactors = FALSE
  )
}

#' Resolve which sources are attempted for a ticker (plan rows + env gates).
ynow_ec_transcript_resolve_sources <- function(ticker) {
  mkt <- ynow_ec_transcript_market(ticker)
  if (!nzchar(mkt)) {
    return(list(
      market = "",
      ticker = "",
      plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
      sources = list(),
      note = "blank_ticker"
    ))
  }
  plan <- ynow_ec_transcript_source_plan(mkt)
  rows <- list()
  for (i in seq_len(nrow(plan))) {
    sid <- plan$source_id[[i]]
    enabled <- TRUE
    gate <- ""
    if (identical(sid, "licensed_api")) {
      keys <- trimws(c(
        Sys.getenv("YNOW_FMP_API_KEY", unset = ""),
        Sys.getenv("FMP_API_KEY", unset = ""),
        Sys.getenv("YNOW_TRANSCRIPT_API_KEY", unset = "")
      ))
      enabled <- any(nzchar(keys))
      gate <- if (enabled) "api_key_present" else "api_key_missing"
    } else if (identical(sid, "seeking_alpha_html")) {
      flag <- tolower(trimws(Sys.getenv("YNOW_SA_SCRAPE", unset = "1")))
      enabled <- !flag %in% c("0", "false", "no", "off")
      gate <- if (enabled) "sa_scrape_on" else "sa_scrape_off"
    } else if (identical(sid, "fugle_earnings_memo")) {
      flag <- tolower(trimws(Sys.getenv("YNOW_FUGLE_SCRAPE", unset = "1")))
      enabled <- !flag %in% c("0", "false", "no", "off")
      gate <- if (enabled) "fugle_on" else "fugle_off"
    } else if (identical(sid, "finmoconf_presentation_pdf")) {
      flag <- tolower(trimws(Sys.getenv("YNOW_FINMOCONF_SCRAPE", unset = "1")))
      enabled <- !flag %in% c("0", "false", "no", "off")
      gate <- if (enabled) "finmoconf_on" else "finmoconf_off"
    } else if (identical(sid, "company_ir") || identical(sid, "company_ir_tw") ||
                 identical(sid, "alphamemo_index")) {
      enabled <- TRUE
      gate <- "human_outbound_only"
    } else if (identical(sid, "sec_8k")) {
      enabled <- TRUE
      gate <- "sec_public"
    } else if (identical(sid, "ir_pdf_html") || identical(sid, "mops_str_direct")) {
      if (exists("ynow_fni_offline_gate", mode = "function")) {
        g <- tryCatch(ynow_fni_offline_gate(ticker, sid), error = function(e) NULL)
        enabled <- is.list(g) && isTRUE(g$enabled)
        gate <- if (is.list(g)) .ynow_ec_ti_chr(g$gate, "known_url_missing") else "allowlist_unloaded"
      } else {
        enabled <- FALSE
        gate <- "allowlist_unloaded"
      }
    }
    rows[[length(rows) + 1L]] <- list(
      rank = as.integer(plan$rank[[i]]),
      source_id = sid,
      automation = plan$automation[[i]],
      credibility = plan$credibility[[i]],
      tos_class = plan$tos_class[[i]],
      enabled = enabled,
      gate = gate,
      legal_note = plan$legal_note[[i]],
      fallback_note = plan$fallback_note[[i]]
    )
  }
  list(
    market = mkt,
    ticker = toupper(trimws(.ynow_ec_ti_chr(ticker))),
    plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
    sources = rows,
    note = "ok"
  )
}

#' Stable slow-cache key for transcript ingest packages.
ynow_ec_transcript_cache_key <- function(market,
                                         ticker,
                                         source_id = "",
                                         url = "",
                                         published = "",
                                         extra = "") {
  mkt <- toupper(trimws(.ynow_ec_ti_chr(market, "US")))
  tk <- toupper(trimws(.ynow_ec_ti_chr(ticker)))
  lex_ver <- "3"
  if (exists("ynow_ec_keyword_lexicon", mode = "function")) {
    lex_ver <- as.character(ynow_ec_keyword_lexicon()$version %||% "3")[1]
    if (!nzchar(lex_ver) || is.na(lex_ver)) lex_ver <- "3"
  }
  raw <- paste(
    "ec_transcript",
    .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
    lex_ver,
    mkt,
    tk,
    .ynow_ec_ti_chr(source_id),
    .ynow_ec_ti_chr(url),
    .ynow_ec_ti_chr(published),
    .ynow_ec_ti_chr(extra),
    sep = "|"
  )
  if (requireNamespace("digest", quietly = TRUE)) {
    paste0("ec_ti_", digest::digest(raw, algo = "sha256", serialize = FALSE))
  } else {
    h <- abs(sum(utf8ToInt(enc2utf8(raw)) * seq_along(utf8ToInt(enc2utf8(raw))))) %% 1e12
    sprintf("ec_ti_%s_%s_%012.0f", mkt, gsub("[^A-Za-z0-9]", "", tk), h)
  }
}

.ynow_ec_ti_cache_get <- function(key) {
  if (!exists(".ynow_slow_cache", inherits = TRUE)) return(NULL)
  tryCatch(.ynow_slow_cache$get(key), error = function(e) NULL)
}

.ynow_ec_ti_cache_set <- function(key, value) {
  if (!exists(".ynow_slow_cache", inherits = TRUE)) return(invisible(FALSE))
  tryCatch({
    .ynow_slow_cache$set(key, value)
    TRUE
  }, error = function(e) FALSE)
}

#' Build readable transcript text from a fetch / disclosure result.
ynow_ec_transcript_text_from_result <- function(fetched) {
  if (!is.list(fetched)) return("")
  parts <- character()
  for (nm in c(
    "transcript_text", "_content", "text", "body", "raw_text", "transcript",
    "excerpt", "outlook_notes", "order_notes", "supply_chain_notes",
    "keyword_order_notes", "keyword_supplier_notes", "keyword_customer_notes",
    "themes"
  )) {
    v <- fetched[[nm]]
    if (is.character(v) && any(nzchar(v))) {
      parts <- c(parts, paste(v[nzchar(v)], collapse = "\n"))
    } else if (is.list(v) && length(v)) {
      flat <- unlist(v)
      if (is.character(flat) && any(nzchar(flat))) {
        parts <- c(parts, paste(flat[nzchar(flat)], collapse = "\n"))
      }
    }
  }
  paste(unique(parts[nzchar(trimws(parts))]), collapse = "\n\n")
}

.ynow_ec_ti_empty_package <- function(ticker, market, reason = "empty") {
  list(
    ok = FALSE,
    status = "empty",
    market = market,
    ticker = toupper(trimws(.ynow_ec_ti_chr(ticker))),
    source_id = "",
    credibility = "",
    title = "",
    url = "",
    published = "",
    transcript_text = "",
    excerpt = "",
    cache_hit = FALSE,
    cache_key = "",
    plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
    empty_reason = reason,
    failure_mode = reason,
    tos_class = "",
    gates = list(),
    fetched = NULL,
    resolve = ynow_ec_transcript_resolve_sources(ticker)
  )
}

.ynow_ec_ti_stub_package <- function(ticker) {
  mkt <- ynow_ec_transcript_market(ticker)
  tk <- toupper(trimws(.ynow_ec_ti_chr(ticker)))
  text <- if (identical(mkt, "TW")) {
    paste(
      "【法說會備忘錄 stub】",
      paste0(tk, " 管理層說明在手訂單與資本支出計畫。"),
      "展望維持審慎；問答聚焦供應鏈與客戶集中度。",
      sep = "\n"
    )
  } else {
    paste(
      "Earnings call transcript stub.",
      paste0(tk, " management discussed backlog, CapEx, and near-term guidance."),
      "Q&A covered supply chain and customer concentration.",
      sep = "\n"
    )
  }
  sid <- if (identical(mkt, "TW")) "fugle_earnings_memo" else "licensed_api"
  key <- ynow_ec_transcript_cache_key(mkt, tk, source_id = sid, published = "stub")
  list(
    ok = TRUE,
    status = "ok",
    market = mkt,
    ticker = tk,
    source_id = sid,
    credibility = if (identical(mkt, "TW")) "estimate" else "management",
    title = paste(tk, "transcript stub"),
    url = "stub://earnings-call",
    published = "stub",
    transcript_text = text,
    excerpt = substr(gsub("\\s+", " ", text), 1L, 420L),
    cache_hit = FALSE,
    cache_key = key,
    plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
    empty_reason = "",
    failure_mode = "",
    tos_class = if (identical(mkt, "TW")) "robots_allow" else "licensed",
    gates = list(),
    fetched = list(
      ok = TRUE,
      status = "ok",
      source_id = sid,
      transcript_text = text,
      excerpt = substr(gsub("\\s+", " ", text), 1L, 420L)
    ),
    resolve = ynow_ec_transcript_resolve_sources(ticker)
  )
}

.ynow_ec_ti_package_from_fetch <- function(ticker, market, fetched, cache_key = "",
                                          cache_hit = FALSE) {
  tk <- toupper(trimws(.ynow_ec_ti_chr(ticker)))
  text <- ynow_ec_transcript_text_from_result(fetched)
  list(
    ok = is.list(fetched) && (
      isTRUE(fetched$ok) || identical(.ynow_ec_ti_chr(fetched$status), "ok")
    ) && nzchar(trimws(text)),
    status = if (nzchar(trimws(text))) "ok" else .ynow_ec_ti_chr(fetched$status, "empty"),
    market = market,
    ticker = tk,
    source_id = .ynow_ec_ti_chr(fetched$source_id),
    credibility = .ynow_ec_ti_chr(fetched$credibility),
    title = .ynow_ec_ti_chr(fetched$title),
    url = .ynow_ec_ti_chr(fetched$url),
    published = .ynow_ec_ti_chr(fetched$published),
    transcript_text = text,
    excerpt = .ynow_ec_ti_chr(fetched$excerpt, substr(gsub("\\s+", " ", text), 1L, 420L)),
    cache_hit = isTRUE(cache_hit),
    cache_key = .ynow_ec_ti_chr(cache_key),
    plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION,
    empty_reason = .ynow_ec_ti_chr(fetched$empty_reason),
    failure_mode = {
      fm <- .ynow_ec_ti_chr(fetched$failure_mode)
      if (!nzchar(fm) && !nzchar(trimws(text))) .ynow_ec_ti_chr(fetched$ir_failure_mode) else fm
    },
    tos_class = .ynow_ec_ti_chr(fetched$tos_class),
    gates = {
      g <- fetched$gates
      if (!is.list(g)) g <- list()
      extra <- fetched$ir_gates
      if (is.list(extra) && length(extra)) g <- c(g, extra)
      g
    },
    fetched = fetched,
    resolve = ynow_ec_transcript_resolve_sources(ticker)
  )
}

#' Ingest earnings-call / 法說 text for a ticker (cached, market-aware).
#' @param force when TRUE, skip slow-cache read.
ynow_ec_transcript_ingest <- function(ticker, force = FALSE) {
  tk <- toupper(trimws(.ynow_ec_ti_chr(ticker)))
  mkt <- ynow_ec_transcript_market(tk)
  if (!nzchar(tk) || !nzchar(mkt)) {
    return(.ynow_ec_ti_empty_package(tk, mkt, "blank_ticker"))
  }
  if (isTRUE(.ynow_ec_ti_stub_on())) {
    return(.ynow_ec_ti_stub_package(tk))
  }

  # Latest-call cache key (source filled after fetch; provisional key by ticker).
  provisional_key <- ynow_ec_transcript_cache_key(mkt, tk, source_id = "latest")
  if (!isTRUE(force)) {
    cached <- .ynow_ec_ti_cache_get(provisional_key)
    if (is.list(cached) && isTRUE(cached$ok) && nzchar(.ynow_ec_ti_chr(cached$transcript_text))) {
      cached$cache_hit <- TRUE
      cached$cache_key <- provisional_key
      return(cached)
    }
  }

  fetched <- NULL
  if (identical(mkt, "TW") && exists("ynow_tw_earnings_call_fetch", mode = "function")) {
    fetched <- tryCatch(ynow_tw_earnings_call_fetch(tk), error = function(e) NULL)
  } else if (exists("ynow_us_earnings_call_fetch", mode = "function")) {
    fetched <- tryCatch(ynow_us_earnings_call_fetch(tk), error = function(e) NULL)
  }

  if (!is.list(fetched)) {
    return(.ynow_ec_ti_empty_package(tk, mkt, "fetch_failed"))
  }

  pkg <- .ynow_ec_ti_package_from_fetch(
    tk, mkt, fetched,
    cache_key = provisional_key,
    cache_hit = FALSE
  )
  # Also store under source-specific key when we have identity.
  if (isTRUE(pkg$ok)) {
    src_key <- ynow_ec_transcript_cache_key(
      mkt, tk,
      source_id = pkg$source_id,
      url = pkg$url,
      published = pkg$published
    )
    pkg$cache_key <- provisional_key
    .ynow_ec_ti_cache_set(provisional_key, pkg)
    .ynow_ec_ti_cache_set(src_key, pkg)
  } else {
    pkg$empty_reason <- .ynow_ec_ti_chr(
      fetched$empty_reason,
      if (identical(mkt, "TW")) "tw_pdf_memo_or_human_only" else "no_transcript_or_8k_or_sa"
    )
  }
  pkg
}

#' Shape ingest package into FNI catalog-style source list.
ynow_ec_transcript_to_fni_sources <- function(pkg,
                                             period = "",
                                             language = "en") {
  if (!is.list(pkg) || !isTRUE(pkg$ok) || !nzchar(trimws(pkg$transcript_text %||% ""))) {
    return(list())
  }
  list(list(
    kind = "catalog",
    text = pkg$transcript_text,
    ticker = pkg$ticker,
    period = if (nzchar(.ynow_ec_ti_chr(period))) period else "catalog",
    language = .ynow_ec_ti_chr(language, "en"),
    filename = paste0("catalog:", pkg$ticker, ":", pkg$source_id),
    catalog_id = .ynow_ec_ti_chr(pkg$fetched$catalog_id %||% pkg$source_id),
    market = pkg$market,
    source_id = pkg$source_id,
    credibility = pkg$credibility,
    url = pkg$url,
    published = pkg$published
  ))
}
