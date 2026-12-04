# ==========================================
# TW earnings-call / 法說會結論 ingest (product path)
# ==========================================
# Preferred automatable (durable / robots-safe):
#   1) Fugle 法說會備忘錄 HTML (Estimate; robots Allow /)
#   2) FinmoConf company page → latest MOPS STR presentation PDF (zh then en)
#      (Estimate; FinmoConf robots Allow / ; Disallow /api/; never call /api/)
#   3) mops_str_direct when a known doc.twse / mopsov /nas/STR/ URL clears
#      allow-list + robots (FinmoConf discovery miss). Not a generic crawl.
# Analysis axis: among usable preferred hits, pick the **newest published/
# event date** as primary (not an older mixed set). Tie-break: Fugle, FinmoConf, then STR.
# company_ir_tw and AlphaMemo free-transcripts: human outbound only
# (AlphaMemo robots /api/ + Terms forbid bots; no AlphaMemo HTML/API scrape).
# Last-resort: Seeking Alpha HTML only when preferred paths empty (credibility last_resort).
# Fail closed / honest empty if Fugle + FinmoConf + SA fail. Never invent amounts.

.ynow_tw_ec_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_tw_ec_num <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) != 1L || !is.finite(v)) NA_real_ else v
}

#' Canonical AlphaMemo public free-transcripts index (human outbound).
ynow_tw_earnings_call_alphamemo_index_url <- function() {
  "https://www.alphamemo.ai/free-transcripts"
}

#' Company IR / 法說 Google query (human outbound; no scrape).
ynow_tw_earnings_call_ir_search_url <- function(ticker) {
  tk <- toupper(trimws(.ynow_tw_ec_chr(ticker)))
  tk <- sub("\\.(TW|TWO)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk)) return("")
  q <- paste(tk, "法說會 簡報 investor relations")
  paste0("https://www.google.com/search?q=", utils::URLencode(q, reserved = TRUE))
}

#' Optional Google query that helps a human find a ticker on AlphaMemo (no scrape).
ynow_tw_earnings_call_alphamemo_search_url <- function(ticker) {
  tk <- toupper(trimws(.ynow_tw_ec_chr(ticker)))
  tk <- sub("\\.(TW|TWO)$", "", tk, ignore.case = TRUE)
  if (!nzchar(tk)) return("")
  q <- paste("site:alphamemo.ai/free-transcripts", tk, "法說會")
  paste0("https://www.google.com/search?q=", utils::URLencode(q, reserved = TRUE))
}

.ynow_tw_ec_empty <- function(ticker, reason = "human_browsable_only") {
  list(
    ok = FALSE,
    status = "empty",
    source_id = "alphamemo_index",
    credibility = "estimate",
    title = "",
    url = "",
    published = "",
    backlog = NA_real_,
    bookings = NA_real_,
    capex = NA_real_,
    themes = character(0),
    excerpt = "",
    order_notes = character(0),
    supply_chain_notes = character(0),
    outlook_notes = character(0),
    empty_reason = reason
  )
}

.ynow_tw_ec_chr_vec <- function(x) {
  if (is.null(x)) return(character(0))
  v <- as.character(unlist(x))
  v <- trimws(v)
  v[nzchar(v) & !is.na(v)]
}

.ynow_tw_ec_merge <- function(primary, secondary) {
  if (!is.list(primary)) return(secondary)
  if (!is.list(secondary)) return(primary)
  pick_num <- function(a, b) {
    if (is.finite(.ynow_tw_ec_num(a))) .ynow_tw_ec_num(a) else .ynow_tw_ec_num(b)
  }
  themes <- unique(c(
    as.character(primary$themes %||% character(0)),
    as.character(secondary$themes %||% character(0))
  ))
  themes <- themes[nzchar(themes)]
  list(
    ok = TRUE,
    status = "ok",
    source_id = .ynow_tw_ec_chr(primary$source_id, .ynow_tw_ec_chr(secondary$source_id)),
    credibility = .ynow_tw_ec_chr(primary$credibility, "estimate"),
    title = {
      t1 <- .ynow_tw_ec_chr(primary$title)
      if (nzchar(t1)) t1 else .ynow_tw_ec_chr(secondary$title)
    },
    url = {
      u1 <- .ynow_tw_ec_chr(primary$url)
      if (nzchar(u1)) u1 else .ynow_tw_ec_chr(secondary$url)
    },
    published = {
      p1 <- .ynow_tw_ec_chr(primary$published)
      if (nzchar(p1)) p1 else .ynow_tw_ec_chr(secondary$published)
    },
    lang = .ynow_tw_ec_chr(primary$lang, .ynow_tw_ec_chr(secondary$lang)),
    backlog = pick_num(primary$backlog, secondary$backlog),
    bookings = pick_num(primary$bookings, secondary$bookings),
    capex = pick_num(primary$capex, secondary$capex),
    themes = themes,
    suppliers = c(primary$suppliers %||% list(), secondary$suppliers %||% list()),
    customers = c(primary$customers %||% list(), secondary$customers %||% list()),
    order_lines = c(primary$order_lines %||% list(), secondary$order_lines %||% list()),
    order_notes = unique(c(
      .ynow_tw_ec_chr_vec(primary$order_notes),
      .ynow_tw_ec_chr_vec(secondary$order_notes)
    )),
    supply_chain_notes = unique(c(
      .ynow_tw_ec_chr_vec(primary$supply_chain_notes),
      .ynow_tw_ec_chr_vec(secondary$supply_chain_notes)
    )),
    outlook_notes = unique(c(
      .ynow_tw_ec_chr_vec(primary$outlook_notes),
      .ynow_tw_ec_chr_vec(secondary$outlook_notes)
    )),
    excerpt = {
      e1 <- .ynow_tw_ec_chr(primary$excerpt)
      if (nzchar(e1)) e1 else .ynow_tw_ec_chr(secondary$excerpt)
    },
    finmoconf_url = .ynow_tw_ec_chr(primary$finmoconf_url, .ynow_tw_ec_chr(secondary$finmoconf_url)),
    finmoconf_zh_url = .ynow_tw_ec_chr(primary$finmoconf_zh_url, .ynow_tw_ec_chr(secondary$finmoconf_zh_url)),
    finmoconf_en_url = .ynow_tw_ec_chr(primary$finmoconf_en_url, .ynow_tw_ec_chr(secondary$finmoconf_en_url)),
    fugle_url = .ynow_tw_ec_chr(primary$fugle_url, .ynow_tw_ec_chr(secondary$fugle_url)),
    sa_url = .ynow_tw_ec_chr(primary$sa_url, .ynow_tw_ec_chr(secondary$sa_url)),
    pdf_bytes = {
      b1 <- suppressWarnings(as.integer(primary$pdf_bytes %||% NA_integer_)[1])
      if (is.finite(b1) && b1 > 0L) b1 else suppressWarnings(as.integer(secondary$pdf_bytes %||% NA_integer_)[1])
    },
    keyword_analysis = primary$keyword_analysis %||% secondary$keyword_analysis,
    supply_report = primary$supply_report,
    keyword_order_notes = .ynow_tw_ec_chr_vec(primary$keyword_order_notes),
    keyword_supplier_notes = .ynow_tw_ec_chr_vec(primary$keyword_supplier_notes),
    keyword_customer_notes = .ynow_tw_ec_chr_vec(primary$keyword_customer_notes),
    customer_notes = unique(c(
      .ynow_tw_ec_chr_vec(primary$customer_notes),
      .ynow_tw_ec_chr_vec(secondary$customer_notes)
    )),
    keyword_trap_flags = unique(c(
      .ynow_tw_ec_chr_vec(primary$keyword_trap_flags),
      .ynow_tw_ec_chr_vec(secondary$keyword_trap_flags)
    )),
    transcript_text = {
      t1 <- .ynow_tw_ec_chr(primary$transcript_text)
      if (nzchar(t1)) t1 else .ynow_tw_ec_chr(secondary$transcript_text)
    },
    tos_class = .ynow_tw_ec_chr(primary$tos_class, .ynow_tw_ec_chr(secondary$tos_class)),
    failure_mode = .ynow_tw_ec_chr(primary$failure_mode, .ynow_tw_ec_chr(secondary$failure_mode))
  )
}

#' Fetch TW earnings-call disclosure for BBLab order research.
#' FinmoConf presentation PDF (Estimate) ∪ Fugle memo → SA HTML last-resort → AlphaMemo outbound empty.
ynow_tw_earnings_call_fetch <- function(ticker) {
  tk <- toupper(trimws(.ynow_tw_ec_chr(ticker)))
  bare <- sub("\\.(TW|TWO)$", "", tk, ignore.case = TRUE)
  meta_links <- list(
    alphamemo_url = ynow_tw_earnings_call_alphamemo_index_url(),
    alphamemo_search_url = ynow_tw_earnings_call_alphamemo_search_url(bare),
    fugle_url = if (exists("ynow_fugle_earnings_call_topic_url", mode = "function")) {
      ynow_fugle_earnings_call_topic_url()
    } else {
      "https://blog.fugle.tw/topic/earnings-call-memo"
    },
    finmoconf_url = if (exists("ynow_finmoconf_company_url", mode = "function")) {
      ynow_finmoconf_company_url(bare)
    } else {
      "https://finmoconf.diveinvest.net/"
    },
    sa_url = if (exists("ynow_sa_earnings_call_index_url", mode = "function")) {
      ynow_sa_earnings_call_index_url(bare)
    } else {
      ""
    },
    ir_url = ynow_tw_earnings_call_ir_search_url(bare)
  )
  if (!nzchar(tk)) {
    return(c(.ynow_tw_ec_empty("", "blank_ticker"), meta_links))
  }
  # US tickers leave TW path alone.
  if (!grepl("\\.(TW|TWO)$", ticker, ignore.case = TRUE) &&
        !grepl("^[0-9]{4}$", bare)) {
    return(c(.ynow_tw_ec_empty(tk, "us_leave_as_is"), meta_links))
  }

  usable <- if (exists("ynow_ec_result_usable", mode = "function")) {
    ynow_ec_result_usable
  } else {
    function(res) {
      is.list(res) && isTRUE(res$ok) && identical(res$status %||% "", "ok")
    }
  }
  extract_fun <- if (exists(".ynow_us_ec_extract_facts", mode = "function")) {
    .ynow_us_ec_extract_facts
  } else {
    NULL
  }

  # Preferred durable stack: Fugle memo, then FinmoConf latest PDF.
  preferred <- list()
  source_rank <- integer(0)
  if (exists("ynow_fugle_earnings_call_fetch", mode = "function")) {
    got_g <- tryCatch(
      ynow_fugle_earnings_call_fetch(bare, extract_fun = extract_fun),
      error = function(e) NULL
    )
    if (isTRUE(usable(got_g))) {
      preferred[[length(preferred) + 1L]] <- got_g
      source_rank <- c(source_rank, 1L)
    }
  }
  if (exists("ynow_finmoconf_earnings_call_fetch", mode = "function")) {
    got_f <- tryCatch(
      ynow_finmoconf_earnings_call_fetch(bare, extract_fun = extract_fun),
      error = function(e) NULL
    )
    if (isTRUE(usable(got_f))) {
      preferred[[length(preferred) + 1L]] <- got_f
      source_rank <- c(source_rank, 2L)
    }
  }
  # Known STR URL only (catalog / operator). No host enumeration.
  mops_gate <- NULL
  if (exists("ynow_fni_mops_str_direct_fetch", mode = "function")) {
    got_m <- tryCatch(
      ynow_fni_mops_str_direct_fetch(bare),
      error = function(e) NULL
    )
    if (isTRUE(usable(got_m))) {
      preferred[[length(preferred) + 1L]] <- got_m
      source_rank <- c(source_rank, 3L)
    } else if (is.list(got_m)) {
      mode <- .ynow_tw_ec_chr(got_m$failure_mode)
      if (nzchar(mode) && !mode %in% c("known_url_missing", "ir_fetch_off")) {
        mops_gate <- got_m
      }
    }
  }
  if (length(preferred) >= 1L) {
    # Analysis axis = newest event/published date; tie-break Fugle then FinmoConf.
    ranked <- if (exists("ynow_ec_rank_by_event_date", mode = "function")) {
      ynow_ec_rank_by_event_date(preferred, source_rank = source_rank)
    } else {
      preferred
    }
    if (length(ranked) == 1L) {
      out1 <- ranked[[1]]
      if (exists("ynow_ec_stamp_info_updated", mode = "function")) {
        out1 <- ynow_ec_stamp_info_updated(out1)
      }
      return(c(out1, meta_links))
    }
    merged <- ranked[[1]]
    for (i in seq_along(ranked)[-1]) {
      merged <- .ynow_tw_ec_merge(merged, ranked[[i]])
    }
    # Keep keyword/order-focus axis on the newest primary (do not re-mix older text).
    if (exists("ynow_ec_stamp_info_updated", mode = "function")) {
      merged <- ynow_ec_stamp_info_updated(merged)
    }
    merged$analysis_axis_source_id <- .ynow_tw_ec_chr(ranked[[1]]$source_id)
    merged$analysis_axis_published <- .ynow_tw_ec_chr(ranked[[1]]$published)
    return(c(merged, meta_links))
  }

  # Last-resort SA only when preferred paths empty.
  if (exists("ynow_sa_earnings_call_fetch_last_resort", mode = "function")) {
    got_sa <- tryCatch(
      ynow_sa_earnings_call_fetch_last_resort(bare, extract_fun = extract_fun),
      error = function(e) NULL
    )
    if (isTRUE(usable(got_sa))) {
      if (exists("ynow_ec_stamp_info_updated", mode = "function")) {
        got_sa <- ynow_ec_stamp_info_updated(got_sa)
      }
      if (is.list(mops_gate)) {
        got_sa$mops_failure_mode <- .ynow_tw_ec_chr(mops_gate$failure_mode)
        got_sa$gates <- mops_gate$gates
        got_sa$outbound_url <- .ynow_tw_ec_chr(mops_gate$outbound_url)
        got_sa$human_outbound <- TRUE
      }
      return(c(got_sa, meta_links))
    }
  }
  empty <- .ynow_tw_ec_empty(bare, "finmoconf_fugle_empty_alphamemo_human_only_sa_empty")
  empty$tos_class <- "human_outbound"
  empty$human_outbound <- TRUE
  if (is.list(mops_gate)) {
    empty$failure_mode <- .ynow_tw_ec_chr(mops_gate$failure_mode)
    empty$gates <- mops_gate$gates
    empty$outbound_url <- .ynow_tw_ec_chr(mops_gate$outbound_url)
  } else {
    sa_off <- tolower(trimws(Sys.getenv("YNOW_SA_SCRAPE", unset = "1"))) %in%
      c("0", "false", "no", "off")
    empty$failure_mode <- if (sa_off) "last_resort_disabled" else "preferred_empty"
  }
  c(empty, meta_links)
}

#' Shape for payload$order_disclosures$earnings_call (numeric facts only when stated).
ynow_tw_earnings_call_to_disclosure <- function(fetched) {
  if (!is.list(fetched)) return(list())
  themes <- fetched$themes %||% character(0)
  if (!is.character(themes)) themes <- as.character(unlist(themes))
  out <- list(
    backlog = .ynow_tw_ec_num(fetched$backlog),
    bookings = .ynow_tw_ec_num(fetched$bookings),
    capex = .ynow_tw_ec_num(fetched$capex),
    themes = themes,
    suppliers = fetched$suppliers %||% list(),
    customers = fetched$customers %||% list(),
    order_lines = fetched$order_lines %||% list(),
    order_notes = .ynow_tw_ec_chr_vec(fetched$order_notes),
    supply_chain_notes = .ynow_tw_ec_chr_vec(fetched$supply_chain_notes),
    outlook_notes = .ynow_tw_ec_chr_vec(fetched$outlook_notes),
    excerpt = .ynow_tw_ec_chr(fetched$excerpt),
    title = .ynow_tw_ec_chr(fetched$title),
    url = .ynow_tw_ec_chr(fetched$url),
    published = .ynow_tw_ec_chr(fetched$published),
    lang = .ynow_tw_ec_chr(fetched$lang),
    source_id = .ynow_tw_ec_chr(fetched$source_id, "alphamemo_index"),
    credibility = .ynow_tw_ec_chr(fetched$credibility, "estimate"),
    status = .ynow_tw_ec_chr(fetched$status, "empty"),
    alphamemo_url = .ynow_tw_ec_chr(fetched$alphamemo_url),
    alphamemo_search_url = .ynow_tw_ec_chr(fetched$alphamemo_search_url),
    fugle_url = .ynow_tw_ec_chr(fetched$fugle_url),
    finmoconf_url = .ynow_tw_ec_chr(fetched$finmoconf_url),
    finmoconf_zh_url = .ynow_tw_ec_chr(fetched$finmoconf_zh_url),
    finmoconf_en_url = .ynow_tw_ec_chr(fetched$finmoconf_en_url),
    sa_url = .ynow_tw_ec_chr(fetched$sa_url),
    ir_url = .ynow_tw_ec_chr(fetched$ir_url),
    empty_reason = .ynow_tw_ec_chr(fetched$empty_reason, "human_browsable_only"),
    failure_mode = .ynow_tw_ec_chr(fetched$failure_mode),
    tos_class = .ynow_tw_ec_chr(fetched$tos_class),
    human_outbound = isTRUE(fetched$human_outbound),
    outbound_url = .ynow_tw_ec_chr(fetched$outbound_url),
    keyword_order_notes = .ynow_tw_ec_chr_vec(fetched$keyword_order_notes),
    keyword_supplier_notes = .ynow_tw_ec_chr_vec(fetched$keyword_supplier_notes),
    keyword_customer_notes = .ynow_tw_ec_chr_vec(fetched$keyword_customer_notes),
    customer_notes = .ynow_tw_ec_chr_vec(fetched$customer_notes),
    keyword_trap_flags = .ynow_tw_ec_chr_vec(fetched$keyword_trap_flags),
    info_updated_at = .ynow_tw_ec_chr(fetched$info_updated_at),
    info_updated_kind = .ynow_tw_ec_chr(fetched$info_updated_kind),
    fetched_at = .ynow_tw_ec_chr(fetched$fetched_at),
    analysis_axis = .ynow_tw_ec_chr(fetched$analysis_axis, "latest_earnings_call"),
    analysis_axis_source_id = .ynow_tw_ec_chr(fetched$analysis_axis_source_id),
    analysis_axis_published = .ynow_tw_ec_chr(fetched$analysis_axis_published),
    supply_report = ynow_supply_report_carry(fetched$supply_report)
  )
  out
}
