# ==========================================
# US earnings-call / transcript ingest (product path)
# ==========================================
# Methodology inspiration (財報狗 Statementdog blog — reading framework only,
# not a scrape target of their site): CEO outlook / CFO near-term guidance /
# CapEx & capital plan / analyst Q&A themes. Product sources (ranked):
# licensed transcript API (env key) → SEC EDGAR 8-K/6-K body (Item 2.02) →
# company IR link-out (human outbound) → allow-listed ir_pdf_html when a known
# URL clears host + robots + ToS (fuller than an 8-K cover) → Seeking Alpha
# HTML scrape as **last-resort** only
# (credibility = last_resort; third-party HTML — not official IR).
# Never invent backlog / bookings / CapEx amounts. Honest empty when all fail.

.ynow_us_ec_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_us_ec_num <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) != 1L || !is.finite(v)) NA_real_ else v
}

#' Seeking Alpha transcripts index URL (human outbound; scrape is last-resort only).
ynow_us_earnings_call_sa_url <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk) || grepl("\\.(TW|TWO)$", tk, ignore.case = TRUE)) return("")
  if (exists("ynow_sa_earnings_call_index_url", mode = "function")) {
    return(ynow_sa_earnings_call_index_url(tk))
  }
  paste0("https://seekingalpha.com/symbol/", utils::URLencode(tk, reserved = TRUE), "/earnings/transcripts")
}

#' SEC EDGAR full-text search for recent 8-K filings (human outbound).
ynow_us_earnings_call_sec_search_url <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk) || grepl("\\.(TW|TWO)$", tk, ignore.case = TRUE)) return("")
  paste0(
    "https://www.sec.gov/edgar/search/#/category=custom&forms=8-K%252C8-K%252FA%252C6-K%252C6-K%252FA&entityName=",
    utils::URLencode(tk, reserved = TRUE)
  )
}

#' Company IR / investor-relations Google query (human outbound; no scrape).
ynow_us_earnings_call_ir_search_url <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk)) return("")
  q <- paste(tk, "investor relations earnings call transcript")
  paste0("https://www.google.com/search?q=", utils::URLencode(q, reserved = TRUE))
}

.ynow_us_ec_api_key <- function() {
  keys <- c(
    Sys.getenv("YNOW_FMP_API_KEY", unset = ""),
    Sys.getenv("FMP_API_KEY", unset = ""),
    Sys.getenv("YNOW_TRANSCRIPT_API_KEY", unset = "")
  )
  keys <- trimws(keys)
  keys <- keys[nzchar(keys)]
  if (!length(keys)) "" else keys[[1]]
}

.ynow_us_ec_money_to_num <- function(piece) {
  piece <- as.character(piece %||% "")[1]
  if (!nzchar(piece)) return(NA_real_)
  # zh-TW: 8.54億元 / 1,404 百萬 / 7,043 萬元 (absolute TWD when unit is 台幣-scale).
  zh <- .ynow_us_ec_money_to_num_zh(piece)
  if (is.finite(zh)) return(zh)
  m <- regexpr(
    "([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b",
    piece,
    ignore.case = TRUE,
    perl = TRUE
  )
  if (m[1] < 0) return(NA_real_)
  hit <- regmatches(piece, m)[1]
  n <- suppressWarnings(as.numeric(sub(
    "^([0-9.]+).*", "\\1", hit, perl = TRUE
  )))
  unit <- tolower(sub(
    "^[0-9.]+\\s*(billion|million|bn|mm|m)\\b.*$",
    "\\1",
    hit,
    ignore.case = TRUE,
    perl = TRUE
  ))
  if (!is.finite(n)) return(NA_real_)
  if (unit %in% c("billion", "bn")) return(n * 1e9)
  if (unit %in% c("million", "mm", "m")) return(n * 1e6)
  NA_real_
}

#' Parse zh-TW money phrases (億／百萬／萬). Returns absolute currency units.
.ynow_us_ec_money_to_num_zh <- function(piece) {
  piece <- as.character(piece %||% "")[1]
  if (!nzchar(piece)) return(NA_real_)
  piece <- gsub(",", "", piece, fixed = TRUE)
  # 1 億 = 1e8, including 億美元. Do not scale it as an English billion (1e9).
  m_usd <- regexpr(
    "([0-9]+(?:\\.[0-9]+)?)\\s*億\\s*美元",
    piece,
    perl = TRUE
  )
  if (m_usd[1] > 0) {
    n <- suppressWarnings(as.numeric(sub(
      "^.*?([0-9]+(?:\\.[0-9]+)?)\\s*億\\s*美元.*$", "\\1",
      regmatches(piece, m_usd)[1], perl = TRUE
    )))
    if (is.finite(n)) return(n * 1e8)
  }
  m_yi <- regexpr("([0-9]+(?:\\.[0-9]+)?)\\s*億\\s*元?", piece, perl = TRUE)
  if (m_yi[1] > 0) {
    n <- suppressWarnings(as.numeric(sub(
      "^.*?([0-9]+(?:\\.[0-9]+)?)\\s*億.*$", "\\1",
      regmatches(piece, m_yi)[1], perl = TRUE
    )))
    if (is.finite(n)) return(n * 1e8)
  }
  m_bai <- regexpr("([0-9]+(?:\\.[0-9]+)?)\\s*百萬", piece, perl = TRUE)
  if (m_bai[1] > 0) {
    n <- suppressWarnings(as.numeric(sub(
      "^.*?([0-9]+(?:\\.[0-9]+)?)\\s*百萬.*$", "\\1",
      regmatches(piece, m_bai)[1], perl = TRUE
    )))
    if (is.finite(n)) return(n * 1e6)
  }
  # 萬元 only. Bare 萬 also matches 萬張 (share lots) and is not a currency amount.
  m_wan <- regexpr("([0-9]+(?:\\.[0-9]+)?)\\s*萬\\s*元", piece, perl = TRUE)
  if (m_wan[1] > 0) {
    n <- suppressWarnings(as.numeric(sub(
      "^.*?([0-9]+(?:\\.[0-9]+)?)\\s*萬.*$", "\\1",
      regmatches(piece, m_wan)[1], perl = TRUE
    )))
    if (is.finite(n)) return(n * 1e4)
  }
  NA_real_
}

#' Conservative party rows for 業務拆解 order research (name + share or amount only).
#' Never invent names or figures; skip vague "a large customer" without identity.
.ynow_us_ec_extract_parties <- function(text) {
  txt <- as.character(text %||% "")[1]
  empty <- list(suppliers = list(), customers = list(), order_lines = list())
  if (!nzchar(txt)) return(empty)
  money_re <- "([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b"
  pct_re <- "([0-9]+(?:\\.[0-9]+)?)\\s*%"
  # Capitalised English name tokens (Apple, TSMC, Foxconn Technology).
  name_re <- "([A-Z][A-Za-z0-9&.'\\-]{1,40}(?:\\s+[A-Z][A-Za-z0-9&.'\\-]{1,40}){0,3})"
  stop_names <- c(
    "The", "Our", "A", "An", "This", "That", "Customer", "Supplier",
    "Major", "Largest", "Key", "Revenue", "Sales", "Net", "Total"
  )

  push_rows <- function(patterns, kind) {
    rows <- list()
    seen <- character(0)
    for (pat in patterns) {
      m <- gregexpr(pat, txt, perl = TRUE)
      if (m[[1]][1] < 0) next
      starts <- as.integer(m[[1]])
      lens <- attr(m[[1]], "match.length")
      for (i in seq_along(starts)) {
        hit <- substr(txt, starts[[i]], starts[[i]] + lens[[i]] - 1L)
        nm_m <- regexpr(name_re, hit, perl = TRUE)
        if (nm_m[1] < 0) next
        nm <- regmatches(hit, nm_m)[1]
        if (!nzchar(nm) || nm %in% seen || nm %in% stop_names) next
        share <- NA_real_
        amt <- NA_real_
        pm <- regexpr(pct_re, hit, ignore.case = TRUE, perl = TRUE)
        if (pm[1] > 0) {
          share <- suppressWarnings(as.numeric(sub(
            "^([0-9.]+).*", "\\1", regmatches(hit, pm)[1], perl = TRUE
          ))) / 100
        }
        mm <- regexpr(money_re, hit, ignore.case = TRUE, perl = TRUE)
        if (mm[1] > 0) amt <- .ynow_us_ec_money_to_num(regmatches(hit, mm)[1])
        if (!is.finite(share) && !is.finite(amt)) next
        seen <- c(seen, nm)
        rows[[length(rows) + 1L]] <- list(
          name = nm,
          share = if (is.finite(share)) share else NA_real_,
          amount = if (is.finite(amt)) amt else NA_real_,
          kind = kind
        )
        if (length(rows) >= 5L) return(rows)
      }
    }
    rows
  }

  customers <- push_rows(c(
    paste0(name_re, "[^.]{0,80}(?:accounted for|contributed|represented|comprised)[^.]{0,50}", pct_re, "[^.]{0,40}(?:revenue|sales)"),
    paste0("(?:[Ll]argest|[Mm]ajor|[Kk]ey) customer[, ]+", name_re, "[^.]{0,60}", pct_re),
    paste0("(?:[Ll]argest|[Mm]ajor|[Kk]ey) customer[, ]+", name_re, "[^.]{0,60}", money_re),
    paste0("[Cc]ustomer ", name_re, "[^.]{0,60}(?:accounted for|contributed)[^.]{0,40}", pct_re)
  ), "customer")

  suppliers <- push_rows(c(
    paste0("(?:[Ll]argest|[Mm]ajor|[Kk]ey) supplier[, ]+", name_re, "[^.]{0,60}", pct_re),
    paste0("(?:[Ll]argest|[Mm]ajor|[Kk]ey) supplier[, ]+", name_re, "[^.]{0,60}", money_re),
    paste0("[Ss]upplier ", name_re, "[^.]{0,60}(?:accounted for|represented)[^.]{0,40}", pct_re)
  ), "supplier")

  order_lines <- push_rows(c(
    paste0("(?:[Oo]rders?|[Bb]ookings?) from ", name_re, "[^.]{0,60}", money_re),
    paste0(name_re, "[^.]{0,40}(?:orders?|bookings?)[^.]{0,40}", money_re)
  ), "order")

  list(suppliers = suppliers, customers = customers, order_lines = order_lines)
}

#' Pull numbers / theme flags / party rows only when the transcript text states them.
#' End goal: feed 業務拆解 order-research buckets (orders / suppliers / customers).
#' Theme flags follow Statementdog reading axes (status-only; no invented amounts).
.ynow_us_ec_extract_facts <- function(text) {
  txt <- as.character(text %||% "")[1]
  out <- list(
    backlog = NA_real_,
    bookings = NA_real_,
    capex = NA_real_,
    excerpt = "",
    themes = character(0),
    suppliers = list(),
    customers = list(),
    order_lines = list()
  )
  if (!nzchar(txt)) return(out)
  # Keep a short excerpt for UI (not a full republished transcript).
  clean <- gsub("\\s+", " ", txt)
  out$excerpt <- substr(clean, 1L, 420L)
  # Capture "$X.X billion/million" near backlog / RPO / bookings / CapEx — no invented amounts.
  grab <- function(patterns) {
    for (pat in patterns) {
      m <- regexpr(pat, txt, ignore.case = TRUE, perl = TRUE)
      if (m[1] < 0) next
      hit <- regmatches(txt, m)[1]
      num_m <- regexpr(
        "([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b",
        hit,
        ignore.case = TRUE,
        perl = TRUE
      )
      if (num_m[1] < 0) next
      piece <- regmatches(hit, num_m)[1]
      n <- .ynow_us_ec_money_to_num(piece)
      if (is.finite(n)) return(n)
    }
    NA_real_
  }
  out$backlog <- grab(c(
    "(?i)(?:remaining performance obligations?|\\bRPO\\b|backlog)[^.]{0,80}(?:of|=|:)?[^.]{0,40}([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b",
    "(?i)([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b[^.]{0,40}(?:remaining performance obligations?|\\bRPO\\b|backlog)"
  ))
  out$bookings <- grab(c(
    "(?i)(?:bookings|net new bookings)[^.]{0,80}(?:of|=|:)?[^.]{0,40}([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b",
    "(?i)([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b[^.]{0,40}(?:bookings|net new bookings)"
  ))
  out$capex <- grab(c(
    "(?i)(?:capital expenditures?|\\bCapEx\\b|capex)[^.]{0,80}(?:of|=|:)?[^.]{0,40}([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b",
    "(?i)([0-9]+(?:\\.[0-9]+)?)\\s*(billion|million|bn|mm|m)\\b[^.]{0,40}(?:capital expenditures?|\\bCapEx\\b|capex)"
  ))
  # zh-TW amount patterns (Fugle memo / TW IR text). Only when stated near keywords.
  grab_zh <- function(patterns) {
    for (pat in patterns) {
      m <- regexpr(pat, txt, perl = TRUE)
      if (m[1] < 0) next
      hit <- regmatches(txt, m)[1]
      n <- .ynow_us_ec_money_to_num_zh(hit)
      if (is.finite(n)) return(n)
    }
    NA_real_
  }
  zh_amt <- "(?:億\\s*元?|百萬|萬\\s*元)"
  if (!is.finite(out$backlog)) {
    out$backlog <- grab_zh(c(
      paste0("在手訂單[^。]{0,40}([0-9,\\.]+)\\s*", zh_amt),
      paste0("([0-9,\\.]+)\\s*", zh_amt, "[^。]{0,20}在手訂單")
    ))
  }
  if (!is.finite(out$bookings)) {
    # (?<!在手) keeps 在手訂單 on backlog. Bare 訂單 still counts when stated alone.
    out$bookings <- grab_zh(c(
      paste0("(?<!在手)(?:新訂單|接單|訂單金額|訂單)[^。]{0,40}([0-9,\\.]+)\\s*", zh_amt),
      paste0("([0-9,\\.]+)\\s*", zh_amt, "[^。]{0,16}(?<!在手)(?:新訂單|接單|訂單金額)")
    ))
  }
  if (!is.finite(out$capex)) {
    out$capex <- grab_zh(c(
      paste0("(?:資本支出|CapEx|capex)[^。]{0,40}([0-9,\\.]+)\\s*", zh_amt),
      paste0("([0-9,\\.]+)\\s*", zh_amt, "[^。]{0,20}(?:資本支出|CapEx|capex)")
    ))
  }
  themes <- character(0)
  if (grepl("(?i)\\b(guidance|outlook|expect(?:s|ed|ing)?\\s+(?:revenue|EPS|margin)|next\\s+quarter)", txt, perl = TRUE) ||
        grepl("展望", txt, fixed = TRUE)) {
    themes <- c(themes, "cfo_guidance")
  }
  if (grepl("(?i)\\b(capital expenditures?|\\bCapEx\\b|capex|capacity\\s+investment|fab\\s+build)", txt, perl = TRUE) ||
        grepl("資本支出", txt, fixed = TRUE)) {
    themes <- c(themes, "capex_plan")
  }
  if (grepl("(?i)\\b(question[- ]and[- ]answer|\\bQ\\s*&\\s*A\\b|analyst\\s+question)", txt, perl = TRUE) ||
        grepl("問答", txt, fixed = TRUE)) {
    themes <- c(themes, "analyst_qa")
  }
  if (grepl("(?i)\\b(long[- ]term|multi[- ]year|secular|competitive\\s+advantage)\\b", txt, perl = TRUE) ||
        grepl("展望", txt, fixed = TRUE)) {
    themes <- c(themes, "ceo_outlook")
  }
  out$themes <- unique(themes)
  parties <- .ynow_us_ec_extract_parties(txt)
  # zh-TW party hints (name + share/% only when both appear nearby).
  zh_parties <- .ynow_us_ec_extract_parties_zh(txt)
  if (length(zh_parties$customers)) {
    parties$customers <- c(parties$customers, zh_parties$customers)
  }
  if (length(zh_parties$suppliers)) {
    parties$suppliers <- c(parties$suppliers, zh_parties$suppliers)
  }
  if (length(zh_parties$order_lines)) {
    parties$order_lines <- c(parties$order_lines, zh_parties$order_lines)
  }
  out$suppliers <- parties$suppliers
  out$customers <- parties$customers
  out$order_lines <- parties$order_lines
  out
}

#' Conservative zh-TW customer/supplier/order rows (share or amount required).
.ynow_us_ec_extract_parties_zh <- function(text) {
  txt <- as.character(text %||% "")[1]
  empty <- list(suppliers = list(), customers = list(), order_lines = list())
  if (!nzchar(txt)) return(empty)
  name_re <- "([\u4e00-\u9fffA-Za-z0-9&]{2,16})"
  stop_names <- c(
    "主要", "最大", "單一", "前大", "營收", "公司", "客戶", "供應商",
    "占營收", "佔營收", "我們", "本期", "其中", "訂單", "展望"
  )
  pct_re <- "([0-9]+(?:\\.[0-9]+)?)\\s*%"
  money_re <- "([0-9,\\.]+)\\s*(?:億\\s*元?|百萬|萬\\s*元)"
  push <- function(patterns, kind) {
    rows <- list()
    seen <- character(0)
    for (pat in patterns) {
      m <- gregexpr(pat, txt, perl = TRUE)
      if (m[[1]][1] < 0) next
      starts <- as.integer(m[[1]])
      lens <- attr(m[[1]], "match.length")
      for (i in seq_along(starts)) {
        hit <- substr(txt, starts[[i]], starts[[i]] + lens[[i]] - 1L)
        nm_m <- regexec(
          "(?:客戶|供應商|來自)(?:為|是|包括)?\\s*([\u4e00-\u9fffA-Za-z0-9&]{2,16})",
          hit,
          perl = TRUE
        )
        parts <- regmatches(hit, nm_m)[[1]]
        if (length(parts) < 2L) next
        nm <- parts[[2]]
        if (!nzchar(nm) || nm %in% seen || nm %in% stop_names) next
        share <- NA_real_
        amt <- NA_real_
        pm <- regexpr(pct_re, hit, perl = TRUE)
        if (pm[1] > 0) {
          share <- suppressWarnings(as.numeric(sub(
            "^([0-9.]+).*", "\\1", regmatches(hit, pm)[1], perl = TRUE
          ))) / 100
        }
        amt <- .ynow_us_ec_money_to_num_zh(hit)
        if (!is.finite(share) && !is.finite(amt)) next
        seen <- c(seen, nm)
        rows[[length(rows) + 1L]] <- list(
          name = nm,
          share = if (is.finite(share)) share else NA_real_,
          amount = if (is.finite(amt)) amt else NA_real_,
          kind = kind
        )
        if (length(rows) >= 5L) return(rows)
      }
    }
    rows
  }
  customers <- push(c(
    paste0("(?:主要|重大|關鍵)?客戶(?:為|是|包括)?\\s*", name_re, "[^。]{0,24}(?:佔|占)[^。]{0,12}", pct_re),
    paste0("(?:主要|重大|關鍵)?客戶(?:為|是|包括)?\\s*", name_re, "[^。]{0,24}", money_re)
  ), "customer")
  suppliers <- push(c(
    paste0("(?:主要|重大|關鍵)?供應商(?:為|是|包括)?\\s*", name_re, "[^。]{0,30}", money_re),
    paste0("(?:主要|重大|關鍵)?供應商(?:為|是|包括)?\\s*", name_re, "[^。]{0,24}(?:佔|占)[^。]{0,12}", pct_re)
  ), "supplier")
  order_lines <- push(c(
    paste0("來自", name_re, "(?:的)?訂單[^。]{0,24}", money_re)
  ), "order")
  list(suppliers = suppliers, customers = customers, order_lines = order_lines)
}

.ynow_us_ec_http_get_text <- function(url, timeout_sec = 12) {
  u <- .ynow_us_ec_chr(url)
  if (!nzchar(u)) return(NULL)
  tryCatch(
    {
      if (requireNamespace("httr", quietly = TRUE)) {
        resp <- httr::GET(u, httr::timeout(timeout_sec))
        if (httr::status_code(resp) >= 400L) return(NULL)
        httr::content(resp, as = "text", encoding = "UTF-8")
      } else if (requireNamespace("httr2", quietly = TRUE)) {
        req <- httr2::request(u) |> httr2::req_timeout(timeout_sec)
        resp <- httr2::req_perform(req)
        httr2::resp_body_string(resp)
      } else {
        NULL
      }
    },
    error = function(e) NULL
  )
}

#' FMP transcript date list → catalog rows (newest first).
ynow_us_ec_fmp_catalog_rows <- function(ticker, max_rows = 12L) {
  api_key <- .ynow_us_ec_api_key()
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk) || !nzchar(api_key)) return(list())
  max_n <- max(1L, as.integer(max_rows)[1])
  urls <- c(
    sprintf(
      "https://financialmodelingprep.com/stable/earning-call-transcript-dates?symbol=%s&apikey=%s",
      utils::URLencode(tk, reserved = TRUE),
      utils::URLencode(api_key, reserved = TRUE)
    ),
    sprintf(
      "https://financialmodelingprep.com/api/v4/earning_call_transcript?symbol=%s&apikey=%s",
      utils::URLencode(tk, reserved = TRUE),
      utils::URLencode(api_key, reserved = TRUE)
    )
  )
  rows <- list()
  for (u in urls) {
    raw <- .ynow_us_ec_http_get_text(u)
    if (!nzchar(raw %||% "")) next
    parsed <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(parsed)) next
    items <- if (is.list(parsed) && !is.null(parsed$content)) {
      list(parsed)
    } else if (is.list(parsed)) {
      parsed
    } else {
      list()
    }
    for (it in items) {
      if (!is.list(it)) next
      pub <- .ynow_us_ec_chr(it$date %||% it$publishedDate %||% it$filingDate %||% "")
      year <- suppressWarnings(as.integer(it$year %||% NA_integer_)[1])
      quarter <- suppressWarnings(as.integer(it$quarter %||% it$period %||% NA_integer_)[1])
      if (!is.finite(year) && nzchar(pub)) {
        year <- suppressWarnings(as.integer(substr(pub, 1L, 4L))[1])
      }
      title <- .ynow_us_ec_chr(
        it$title,
        paste(tk, if (is.finite(year) && is.finite(quarter)) paste0("Q", quarter, " ", year) else pub, "transcript")
      )
      link <- .ynow_us_ec_chr(it$url %||% it$link %||% "")
      rows[[length(rows) + 1L]] <- ynow_ec_catalog_row(
        source_id = "licensed_api",
        published = pub,
        title = title,
        url = link,
        label = if (nzchar(pub)) pub else title,
        year = if (is.finite(year)) year else NULL,
        quarter = if (is.finite(quarter)) quarter else NULL,
        credibility = "management"
      )
      if (length(rows) >= max_n) break
    }
    if (length(rows)) break
  }
  if (length(rows) > max_n) rows <- rows[seq_len(max_n)]
  rows
}

#' Fetch one FMP catalog row (year/quarter when present).
ynow_us_ec_from_fmp_row <- function(ticker, row) {
  api_key <- .ynow_us_ec_api_key()
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk) || !nzchar(api_key) || !is.list(row)) return(NULL)
  year <- suppressWarnings(as.integer(row$year %||% NA_integer_)[1])
  quarter <- suppressWarnings(as.integer(row$quarter %||% NA_integer_)[1])
  if (is.finite(year) && is.finite(quarter)) {
    urls <- c(
      sprintf(
        "https://financialmodelingprep.com/stable/earning-call-transcript?symbol=%s&year=%s&quarter=%s&apikey=%s",
        utils::URLencode(tk, reserved = TRUE), year, quarter,
        utils::URLencode(api_key, reserved = TRUE)
      ),
      sprintf(
        "https://financialmodelingprep.com/api/v3/earning_call_transcript/%s?year=%s&quarter=%s&apikey=%s",
        utils::URLencode(tk, reserved = TRUE), year, quarter,
        utils::URLencode(api_key, reserved = TRUE)
      )
    )
    for (u in urls) {
      got <- .ynow_us_ec_from_fmp_url(tk, api_key, u)
      if (is.list(got)) return(got)
    }
  }
  .ynow_us_ec_from_fmp(tk, api_key)
}

.ynow_us_ec_from_fmp_url <- function(ticker, api_key, url) {
  raw <- .ynow_us_ec_http_get_text(url)
  if (!nzchar(raw %||% "")) return(NULL)
  parsed <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) return(NULL)
  row <- if (is.list(parsed) && !is.null(parsed$content)) {
    parsed
  } else if (is.list(parsed) && length(parsed) >= 1L && is.list(parsed[[1]])) {
    parsed[[1]]
  } else {
    NULL
  }
  if (is.null(row)) return(NULL)
  content <- .ynow_us_ec_chr(row$content %||% row$transcript %||% row$text %||% "")
  if (!nzchar(content)) return(NULL)
  body <- row
  body$`_content` <- content
  .ynow_us_ec_facts_from_fmp_body(ticker, body, url)
}

.ynow_us_ec_facts_from_fmp_body <- function(ticker, body, used) {
  facts <- .ynow_us_ec_extract_facts(body$`_content`)
  out <- list(
    ok = TRUE,
    status = if (is.finite(facts$backlog) || is.finite(facts$bookings) ||
                 is.finite(facts$capex) || nzchar(facts$excerpt) ||
                 length(facts$suppliers) || length(facts$customers) ||
                 length(facts$order_lines)) {
      "ok"
    } else {
      "empty"
    },
    source_id = "licensed_api",
    credibility = "management",
    title = .ynow_us_ec_chr(
      body$title %||% body$symbol %||% paste(ticker, "earnings call transcript"),
      paste(ticker, "earnings call transcript")
    ),
    url = .ynow_us_ec_chr(body$url %||% body$link %||% ""),
    published = .ynow_us_ec_chr(body$date %||% body$publishedDate %||% ""),
    backlog = facts$backlog,
    bookings = facts$bookings,
    capex = facts$capex,
    themes = facts$themes,
    suppliers = facts$suppliers %||% list(),
    customers = facts$customers %||% list(),
    order_lines = facts$order_lines %||% list(),
    excerpt = facts$excerpt,
    api_endpoint_host = tryCatch(httr::parse_url(used)$hostname, error = function(e) "financialmodelingprep.com")
  )
  if (exists(".ynow_ec_finalize_with_keywords", mode = "function")) {
    out <- .ynow_ec_finalize_with_keywords(out, text = body$`_content`)
  }
  out
}

#' Lightweight SEC catalog placeholder (latest 8-K/6-K only).
ynow_us_ec_sec_catalog_row <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk)) return(NULL)
  ynow_ec_catalog_row(
    source_id = "sec_8k",
    published = "",
    title = paste(tk, "SEC 8-K / 6-K"),
    url = ynow_us_earnings_call_sec_search_url(tk),
    label = "SEC 8-K",
    credibility = "filing"
  )
}

.ynow_us_ec_from_fmp <- function(ticker, api_key) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk) || !nzchar(api_key)) return(NULL)
  if (!requireNamespace("httr", quietly = TRUE) && !requireNamespace("httr2", quietly = TRUE)) {
    return(NULL)
  }
  # Prefer year/quarter-less latest transcript endpoints when licensed key exists.
  urls <- c(
    sprintf(
      "https://financialmodelingprep.com/stable/earning-call-transcript?symbol=%s&apikey=%s",
      utils::URLencode(tk, reserved = TRUE),
      utils::URLencode(api_key, reserved = TRUE)
    ),
    sprintf(
      "https://financialmodelingprep.com/api/v4/earning_call_transcript?symbol=%s&apikey=%s",
      utils::URLencode(tk, reserved = TRUE),
      utils::URLencode(api_key, reserved = TRUE)
    )
  )
  body <- NULL
  used <- ""
  for (u in urls) {
    raw <- .ynow_us_ec_http_get_text(u)
    if (!nzchar(raw %||% "")) next
    parsed <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(parsed)) next
    # Shape: list of transcripts or single object.
    row <- if (is.list(parsed) && !is.null(parsed$content)) {
      parsed
    } else if (is.list(parsed) && length(parsed) >= 1L && is.list(parsed[[1]])) {
      parsed[[1]]
    } else {
      NULL
    }
    if (is.null(row)) next
    content <- .ynow_us_ec_chr(row$content %||% row$transcript %||% row$text %||% "")
    if (!nzchar(content)) next
    body <- row
    body$`_content` <- content
    used <- u
    break
  }
  if (is.null(body)) return(NULL)
  .ynow_us_ec_facts_from_fmp_body(tk, body, used)
}

.ynow_us_ec_from_sec_8k <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk)) return(NULL)
  if (!exists("cached_fetch_sec_report_notes", mode = "function") &&
        !exists("fetch_sec_report_notes", mode = "function")) {
    return(NULL)
  }
  fetch_fn <- if (exists("cached_fetch_sec_report_notes", mode = "function")) {
    cached_fetch_sec_report_notes
  } else {
    fetch_sec_report_notes
  }
  res <- tryCatch(fetch_fn(tk, "8-K", max_chars = 4000L), error = function(e) NULL)
  if (!is.list(res) || !isTRUE(res$ok %||% FALSE)) return(NULL)
  # Python sec_report_notes returns parallel lists: short_names / urls /
  # excerpts / full_texts (see deep_scraper._sec_empty_result). Older probes
  # looked for title/text and always got empty → skipped free SEC path.
  titles <- as.character(unlist(res$short_names %||% character(0)))
  urls <- as.character(unlist(res$urls %||% character(0)))
  texts_full <- as.character(unlist(res$full_texts %||% character(0)))
  texts_ex <- as.character(unlist(res$excerpts %||% character(0)))
  texts <- if (length(texts_full)) texts_full else texts_ex
  # Legacy / alternate shapes (keep as fallback only).
  if (!length(titles)) {
    titles <- as.character(res$title %||% res$note_title %||% character(0))
  }
  if (!length(texts)) {
    texts <- as.character(res$text %||% res$note_text %||% character(0))
  }
  if (!length(urls)) {
    urls <- as.character(res$url %||% res$note_url %||% character(0))
  }
  if (!length(texts) && nzchar(.ynow_us_ec_chr(res$primary_text %||% ""))) {
    texts <- .ynow_us_ec_chr(res$primary_text)
    titles <- .ynow_us_ec_chr(res$form %||% "8-K")
    urls <- .ynow_us_ec_chr(res$primary_doc_url %||% "")
  }
  pick <- 1L
  if (length(titles)) {
    hit <- which(grepl(
      "2\\.02|Results of Operations|earnings|transcript|Exhibit\\s*99",
      titles,
      ignore.case = TRUE
    ))
    if (length(hit)) pick <- hit[[1]]
  }
  text <- if (length(texts) >= pick) texts[[pick]] else paste(texts, collapse = "\n")
  if (!nzchar(text) && length(res$text)) {
    text <- paste(as.character(res$text), collapse = "\n")
  }
  if (!nzchar(text) && is.list(res) && !is.null(res$note_text)) {
    text <- paste(as.character(unlist(res$note_text)), collapse = "\n")
  }
  if (!nzchar(text)) {
    for (nm in c("text", "body", "content", "excerpts", "full_texts")) {
      if (!is.null(res[[nm]])) {
        text <- paste(as.character(unlist(res[[nm]])), collapse = "\n")
        if (nzchar(text)) break
      }
    }
  }
  # Cap extractor input (full_texts can be long HTML-stripped bodies).
  if (nzchar(text) && nchar(text) > 24000L) {
    text <- substr(text, 1L, 24000L)
  }
  facts <- .ynow_us_ec_extract_facts(text)
  out <- list(
    ok = TRUE,
    status = if (is.finite(facts$backlog) || is.finite(facts$bookings) ||
                 is.finite(facts$capex) || nzchar(facts$excerpt) ||
                 length(facts$suppliers) || length(facts$customers) ||
                 length(facts$order_lines)) {
      "ok"
    } else {
      "empty"
    },
    source_id = "sec_8k",
    credibility = "filing",
    title = .ynow_us_ec_chr(
      if (length(titles) >= pick) titles[[pick]] else res$form,
      paste(tk, "SEC 8-K / 6-K")
    ),
    url = .ynow_us_ec_chr(
      if (length(urls) >= pick) urls[[pick]] else res$primary_doc_url,
      ""
    ),
    published = .ynow_us_ec_chr(res$filing_date %||% res$report_date %||% ""),
    backlog = facts$backlog,
    bookings = facts$bookings,
    capex = facts$capex,
    themes = facts$themes,
    suppliers = facts$suppliers %||% list(),
    customers = facts$customers %||% list(),
    order_lines = facts$order_lines %||% list(),
    excerpt = facts$excerpt
  )
  if (exists(".ynow_ec_finalize_with_keywords", mode = "function")) {
    out <- .ynow_ec_finalize_with_keywords(out, text = text)
  }
  out
}

.ynow_us_ec_empty <- function(ticker, reason = "undisclosed") {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  list(
    ok = FALSE,
    status = "empty",
    source_id = "empty",
    credibility = "management",
    title = "",
    url = "",
    published = "",
    backlog = NA_real_,
    bookings = NA_real_,
    capex = NA_real_,
    themes = character(0),
    suppliers = list(),
    customers = list(),
    order_lines = list(),
    excerpt = "",
    empty_reason = reason
  )
}

#' TRUE when an allow-listed IR body should replace a short 8-K cover.
#' Licensed results are not passed here. A long 8-K that already has Q&A stays.
.ynow_us_ec_prefer_ir_over_sec_cover <- function(sec, ir) {
  if (!is.list(ir) || !isTRUE(ir$ok) || !identical(.ynow_us_ec_chr(ir$status), "ok")) {
    return(FALSE)
  }
  ir_txt <- .ynow_us_ec_chr(ir$transcript_text)
  if (!nzchar(ir_txt)) ir_txt <- .ynow_us_ec_chr(ir$excerpt)
  if (!nzchar(ir_txt)) return(FALSE)
  if (!is.list(sec) || !isTRUE(sec$ok) || !identical(.ynow_us_ec_chr(sec$status), "ok")) {
    return(TRUE)
  }
  sec_txt <- .ynow_us_ec_chr(sec$transcript_text)
  if (!nzchar(sec_txt)) sec_txt <- .ynow_us_ec_chr(sec$excerpt)
  if (nchar(ir_txt) <= nchar(sec_txt)) return(FALSE)
  nchar(sec_txt) < 2500L &&
    !grepl("Question-and-Answer|Q&A Session|問答", sec_txt, ignore.case = TRUE)
}

.ynow_us_ec_attach_ir_gate <- function(res, ir) {
  if (!is.list(res) || !is.list(ir)) return(res)
  mode <- .ynow_us_ec_chr(ir$failure_mode)
  if (!nzchar(mode) || identical(mode, "known_url_missing") || identical(mode, "ir_fetch_off")) {
    return(res)
  }
  res$ir_failure_mode <- mode
  res$ir_gates <- if (is.list(ir$gates)) ir$gates else list()
  res$ir_outbound_url <- .ynow_us_ec_chr(ir$outbound_url)
  if (isTRUE(ir$human_outbound)) res$human_outbound <- TRUE
  res
}

#' Fetch US earnings-call disclosure for BBLab order research.
#' @return list with facts fields (backlog/bookings/…) plus meta links.
ynow_us_earnings_call_fetch <- function(ticker) {
  tk <- toupper(trimws(.ynow_us_ec_chr(ticker)))
  tk <- sub("\\.(US)$", "", tk, ignore.case = TRUE)
  meta_links <- list(
    sa_url = ynow_us_earnings_call_sa_url(tk),
    sec_url = ynow_us_earnings_call_sec_search_url(tk),
    ir_url = ynow_us_earnings_call_ir_search_url(tk)
  )
  if (!nzchar(tk) || grepl("\\.(TW|TWO)$", ticker, ignore.case = TRUE)) {
    return(c(.ynow_us_ec_empty(tk, "tw_leave_as_is"), meta_links))
  }
  usable <- if (exists("ynow_ec_result_usable", mode = "function")) {
    ynow_ec_result_usable
  } else {
    function(res) is.list(res) && isTRUE(res$ok) && identical(res$status %||% "", "ok")
  }
  .us_ec_finalize <- function(res) {
    if (!is.list(res)) return(res)
    if (exists("ynow_ec_stamp_info_updated", mode = "function")) {
      res <- ynow_ec_stamp_info_updated(res)
    }
    res
  }
  # Durable stack: licensed transcript API → SEC 8-K/6-K → allow-listed IR
  # (only when it is fuller than an 8-K cover) → SA last-resort.
  # company_ir stays a human outbound link (meta_links$ir_url).
  # 1) Licensed API when key present (env only — never committed).
  api_key <- .ynow_us_ec_api_key()
  if (nzchar(api_key)) {
    licensed <- tryCatch(.ynow_us_ec_from_fmp(tk, api_key), error = function(e) NULL)
    if (isTRUE(usable(licensed))) {
      licensed$tos_class <- "licensed"
      return(c(.us_ec_finalize(licensed), meta_links))
    }
  }
  # 2) SEC 8-K / 6-K primary body (Item 2.02 when titled).
  sec <- tryCatch(.ynow_us_ec_from_sec_8k(tk), error = function(e) NULL)
  # 3) Allow-listed IR PDF/HTML. Unknown hosts are not requested.
  ir <- NULL
  if (exists("ynow_fni_ir_pdf_html_fetch", mode = "function")) {
    ir <- tryCatch(ynow_fni_ir_pdf_html_fetch(tk), error = function(e) NULL)
  }
  if (isTRUE(.ynow_us_ec_prefer_ir_over_sec_cover(sec, ir))) {
    ir$tos_class <- .ynow_us_ec_chr(ir$tos_class, "robots_allow")
    if (isTRUE(usable(sec))) ir$sec_cover_deferred <- TRUE
    return(c(.us_ec_finalize(ir), meta_links))
  }
  if (isTRUE(usable(sec))) {
    sec$tos_class <- "official_public"
    sec <- .ynow_us_ec_attach_ir_gate(sec, ir)
    return(c(.us_ec_finalize(sec), meta_links))
  }
  # 4) Seeking Alpha HTML — last-resort only (third-party; not official IR).
  if (exists("ynow_sa_earnings_call_fetch_last_resort", mode = "function")) {
    sa <- tryCatch(
      ynow_sa_earnings_call_fetch_last_resort(tk, extract_fun = .ynow_us_ec_extract_facts),
      error = function(e) NULL
    )
    if (isTRUE(usable(sa))) {
      return(c(.us_ec_finalize(sa), meta_links))
    }
  }
  # 5) Honest empty + outbound IR / SEC / SA links for humans.
  empty <- .ynow_us_ec_empty(tk, "no_transcript_or_8k_or_sa")
  empty$tos_class <- "human_outbound"
  empty <- .ynow_us_ec_attach_ir_gate(empty, ir)
  if (nzchar(.ynow_us_ec_chr(empty$ir_failure_mode))) {
    empty$failure_mode <- empty$ir_failure_mode
    empty$gates <- empty$ir_gates
  } else {
    sa_off <- tolower(trimws(Sys.getenv("YNOW_SA_SCRAPE", unset = "1"))) %in%
      c("0", "false", "no", "off")
    empty$failure_mode <- if (sa_off) "last_resort_disabled" else "preferred_empty"
  }
  c(empty, meta_links)
}

#' Shape for payload$order_disclosures$earnings_call → 業務拆解 order research.
#' Surface only 訂單／主要供應商／主要客戶 (+ order-relevant traps).
.ynow_ec_kw_disclosure_fields <- function(fetched) {
  chr_vec <- function(x) {
    v <- as.character(unlist(x %||% character(0)))
    trimws(v[nzchar(trimws(v))])
  }
  list(
    keyword_order_notes = chr_vec(fetched$keyword_order_notes),
    keyword_supplier_notes = chr_vec(fetched$keyword_supplier_notes),
    keyword_customer_notes = chr_vec(fetched$keyword_customer_notes),
    keyword_trap_flags = chr_vec(fetched$keyword_trap_flags),
    customer_notes = chr_vec(fetched$customer_notes),
    info_updated_at = .ynow_us_ec_chr(fetched$info_updated_at),
    info_updated_kind = .ynow_us_ec_chr(fetched$info_updated_kind),
    fetched_at = .ynow_us_ec_chr(fetched$fetched_at),
    analysis_axis = .ynow_us_ec_chr(fetched$analysis_axis, "latest_earnings_call"),
    analysis_axis_source_id = .ynow_us_ec_chr(fetched$analysis_axis_source_id),
    analysis_axis_published = .ynow_us_ec_chr(fetched$analysis_axis_published)
  )
}

ynow_us_earnings_call_to_disclosure <- function(fetched) {
  if (!is.list(fetched)) return(list())
  themes <- fetched$themes %||% character(0)
  if (!is.character(themes)) themes <- as.character(unlist(themes))
  out <- list(
    backlog = .ynow_us_ec_num(fetched$backlog),
    bookings = .ynow_us_ec_num(fetched$bookings),
    capex = .ynow_us_ec_num(fetched$capex),
    themes = themes,
    suppliers = fetched$suppliers %||% list(),
    customers = fetched$customers %||% list(),
    order_lines = fetched$order_lines %||% list(),
    excerpt = .ynow_us_ec_chr(fetched$excerpt),
    title = .ynow_us_ec_chr(fetched$title),
    url = .ynow_us_ec_chr(fetched$url),
    published = .ynow_us_ec_chr(fetched$published),
    source_id = .ynow_us_ec_chr(fetched$source_id, "empty"),
    credibility = .ynow_us_ec_chr(fetched$credibility, "management"),
    status = .ynow_us_ec_chr(fetched$status, "empty"),
    sa_url = .ynow_us_ec_chr(fetched$sa_url),
    sec_url = .ynow_us_ec_chr(fetched$sec_url),
    ir_url = .ynow_us_ec_chr(fetched$ir_url),
    failure_mode = .ynow_us_ec_chr(fetched$failure_mode),
    ir_failure_mode = .ynow_us_ec_chr(fetched$ir_failure_mode),
    tos_class = .ynow_us_ec_chr(fetched$tos_class),
    human_outbound = isTRUE(fetched$human_outbound)
  )
  out <- c(out, .ynow_ec_kw_disclosure_fields(fetched))
  out$supply_report <- ynow_supply_report_carry(fetched$supply_report)
  out
}
