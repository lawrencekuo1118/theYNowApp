#!/usr/bin/env Rscript
# Global Prediction (standalone): boards, parsers, crowd agreement, brand colors, UI wiring.
# Run: cd app_28.0/tests && YNOW_DEBUG_SKIP_PY=1 Rscript test_global_prediction.R
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
fx_dir <- file.path(test_dir, "fixtures", "global_prediction")

fail <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

# Fast-tier stand-in so TTL / invalidate tests do not need web_crawler.R.
if (requireNamespace("cachem", quietly = TRUE)) {
  .ynow_fast_cache <- cachem::cache_mem(max_size = 8 * 1024^2, max_age = 3600)
}

sys.source(
  file.path(app_dir, "global_prediction_module.R"),
  envir = environment(),
  keep.source = FALSE
)

check(
  "board ids Economic/Finance/Company",
  identical(gp_board_ids(), c("economic", "finance", "company"))
)
check("norm board aliases", identical(gp_norm_board("econ"), "economic") &&
        identical(gp_norm_board("Financials"), "finance") &&
        identical(gp_norm_board("stocks"), "company"))

eco <- gp_board_sources("economic")
fin <- gp_board_sources("finance")
co <- gp_board_sources("company")
check("economic monthly+ freq", all(c("monthly", "annual") %in% eco$kalshi_freq))
check("finance monthly+ freq", all(c("monthly", "annual") %in% fin$kalshi_freq))
check("economic kalshi Economics", "Economics" %in% eco$kalshi_categories)
check("economic poly economy+commodities", all(c("economy", "commodities") %in% eco$poly_tags))
check("finance kalshi Financials", "Financials" %in% fin$kalshi_categories)
check(
  "finance poly monthly+indices",
  any(c("monthly", "indices", "indicies") %in% fin$poly_tags)
)
check("company filter off for category union", isFALSE(co$company_filter))
check("company kalshi big tech tag", identical(co$kalshi_tags, "Big Tech & Business") &&
        identical(co$kalshi_categories, "Science and Technology"))
check("company polymarket big-tech tag", identical(co$poly_tags, "big-tech"))
check(
  "daily and hourly are excluded",
  !gp_kalshi_frequency_allowed("daily") &&
    !gp_kalshi_frequency_allowed("Hourly") &&
    !gp_kalshi_frequency_allowed("") &&
    !gp_kalshi_frequency_allowed("unknown") &&
    gp_kalshi_frequency_allowed("custom") &&
    gp_kalshi_frequency_allowed("one_off") &&
    gp_kalshi_frequency_allowed("monthly") &&
    gp_kalshi_frequency_allowed("weekly") &&
    !gp_poly_recurrence_allowed("daily") &&
    gp_poly_recurrence_allowed("monthly") &&
    gp_poly_recurrence_allowed("")
)
check(
  "board sources do not ship a static theme catalog",
  is.null(eco$theme_buckets) && is.null(fin$theme_buckets) && is.null(co$theme_buckets)
)
check(
  "waymo series maps to waymo",
  identical(gp_company_key_for_market("Where will Waymo operate?", "KXWAYMOCITY"), "waymo")
)
check(
  "openai tag maps to openai",
  identical(gp_company_key_for_market("hardware", tag_slug = "openai"), "openai")
)
waymo_parsed <- gp_parse_kalshi_search_events(
  list(
    list(
      series_ticker = "KXDAILY",
      event_title = "Daily thing",
      markets = list(list(
        ticker = "KXDAILY-1", title = "Daily thing",
        last_price_dollars = "0.5000", status = "open"
      ))
    ),
    list(
      series_ticker = "KXWAYMOCITY",
      event_title = "Where will Waymo operate this year?",
      markets = list(list(
        ticker = "KXWAYMOCITY-26DEC-LAS",
        title = "Will Waymo operate in Las Vegas?",
        yes_subtitle = "Las Vegas, NV",
        last_price_dollars = "0.6300",
        status = "open"
      ))
    )
  ),
  theme_id = "big_tech",
  freq_by_series = list(KXDAILY = "daily", KXWAYMOCITY = "custom")
)
check(
  "kalshi search drops daily and keeps Waymo",
  nrow(waymo_parsed) == 1L &&
    identical(waymo_parsed$market_id[[1]], "KXWAYMOCITY-26DEC-LAS") &&
    identical(waymo_parsed$title[[1]], "Las Vegas, NV")
)
check(
  "polymarket recurrence gate",
  isFALSE(gp_poly_event_frequency_ok(
    list(seriesSlug = "max-chatbot-arena"),
    list(rec = list("max-chatbot-arena" = "daily"), ok = list("max-chatbot-arena" = TRUE))
  )) &&
    isTRUE(gp_poly_event_frequency_ok(
      list(seriesSlug = "largest-company"),
      list(rec = list("largest-company" = "monthly"), ok = list("largest-company" = TRUE))
    )) &&
    isTRUE(gp_poly_event_frequency_ok(list(title = "one off"), list(rec = list(), ok = list()))) &&
    isFALSE(gp_poly_event_frequency_ok(
      list(seriesSlug = "missing"),
      list(rec = list(missing = ""), ok = list(missing = FALSE))
    ))
)

reg <- gp_theme_registry("US")
check("theme registry is empty", nrow(reg) == 0L && !"fed_rates" %in% reg$theme_id)

check("company TW/US filter TSMC", isTRUE(gp_is_tw_us_listed_title("Will TSMC (2330) beat EPS?")))
check("company TW/US filter Apple", isTRUE(gp_is_tw_us_listed_title("Apple (AAPL) market cap")))
check("company filter rejects politics", isFALSE(gp_is_tw_us_listed_title("Who wins the election?")))

cols <- gp_brand_colors()
check("Kalshi brand hex", identical(cols$kalshi, "#00D66C"))
check("Polymarket brand hex", identical(cols$polymarket, "#2E5CFF"))
check("FEEX brand hex", identical(cols$feex, "#C17A2E"))

feex <- gp_fetch_feex_theme("tw_equity", use_cache = FALSE)
check("FEEX honest empty ok=FALSE", isFALSE(feex$ok))
check("FEEX never invents quotes", is.data.frame(feex$quotes) && nrow(feex$quotes) == 0L)
check("FEEX status defunct", identical(feex$status, "defunct") || identical(feex$error, "feex_no_public_feed"))

kalshi_raw <- jsonlite::fromJSON(
  file.path(fx_dir, "kalshi_markets.json"),
  simplifyVector = FALSE
)
kq <- gp_parse_kalshi_markets(kalshi_raw, theme_id = "fed_rates", limit = 3L)
check("kalshi parse rows", is.data.frame(kq) && nrow(kq) >= 1L)
check("kalshi venue tag", all(kq$venue == "kalshi"))
check("kalshi yes_prob in [0,1]", all(is.finite(kq$yes_prob) & kq$yes_prob >= 0 & kq$yes_prob <= 1))
check(
  "kalshi series_ticker derived",
  all(nzchar(as.character(kq$series_ticker))) &&
    identical(as.character(kq$series_ticker[[1]]), "KXRATECUT")
)
check("kalshi no invented on empty", nrow(gp_parse_kalshi_markets(list(), "fed_rates")) == 0L)
check(
  "kalshi bad json path empty",
  nrow(gp_parse_kalshi_markets(list(markets = list(list(ticker = "X"))), "fed_rates")) == 0L
)

poly_raw <- jsonlite::fromJSON(
  file.path(fx_dir, "polymarket_events.json"),
  simplifyVector = FALSE
)
pq <- gp_parse_polymarket_events(poly_raw, theme_id = "fed_rates", limit = 3L)
check("polymarket parse rows", is.data.frame(pq) && nrow(pq) >= 1L)
check("polymarket venue tag", all(pq$venue == "polymarket"))
check("polymarket yes_prob in [0,1]", all(is.finite(pq$yes_prob) & pq$yes_prob >= 0 & pq$yes_prob <= 1))
check(
  "polymarket stores the event title from the crawl",
  identical(as.character(pq$event_title[[1]]), "How many Fed rate cuts in 2026?")
)
check(
  "polymarket history_token from Yes clobTokenIds",
  {
    tok <- as.character(pq$history_token[pq$market_id == "616902"])
    length(tok) == 1L && grepl("^1003792085596261510", tok)
  }
)
check("polymarket empty fail-closed", nrow(gp_parse_polymarket_events(list(), "fed_rates")) == 0L)
check("bad json string is empty", nrow(gp_parse_kalshi_markets("{", "fed_rates")) == 0L)
check("null json is empty", nrow(gp_parse_kalshi_markets("null", "fed_rates")) == 0L)

mod_src_early <- paste(
  readLines(file.path(app_dir, "global_prediction_module.R"), warn = FALSE, encoding = "UTF-8"),
  collapse = "\n"
)
check(
  "poly board empty-array guard uses length (not payload[[1]])",
  !grepl("!is.null(payload[[1]])", mod_src_early, fixed = TRUE) &&
    grepl(
      "is.null(payload$events) && length(payload) > 0L",
      mod_src_early,
      fixed = TRUE
    )
)
check(
  "board button handlers only set_board (no inline do_fetch)",
  {
    m <- gregexpr(
      "shiny::observeEvent\\(input\\$board_(economic|finance|company),\\s*\\{([^}]*)\\}",
      mod_src_early,
      perl = TRUE
    )
    starts <- as.integer(m[[1]])
    lens <- attr(m[[1]], "match.length")
    if (length(starts) < 3L || any(starts < 0L)) return(FALSE)
    bodies <- substring(mod_src_early, starts, starts + lens - 1L)
    length(bodies) >= 3L && !any(grepl("do_fetch\\(", bodies))
  }
)
finance_switch <- tryCatch(
  {
    gp_invalidate_crawl_cache(NULL)
    gp_fetch_snapshot(
      board = "finance",
      use_cache = TRUE,
      limit_per_venue = 8L,
      trigger = "manual_refresh",
      layer = "discovery"
    )
  },
  error = function(e) e
)
check(
  "finance manual_refresh after invalidate does not throw",
  is.list(finance_switch) && !inherits(finance_switch, "error") &&
    identical(finance_switch$board, "finance")
)

cents_path <- file.path(fx_dir, "kalshi_cents.json")
if (file.exists(cents_path)) {
  cents <- gp_parse_kalshi_markets(
    jsonlite::fromJSON(cents_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    limit = 10L
  )
  legacy <- cents$yes_prob[cents$market_id == "KXRATECUT-LEGACY"]
  check("legacy cents are a probability", length(legacy) == 1L && isTRUE(all.equal(legacy, 0.45)))
  check(
    "out-of-range dollar text is not rescaled",
    !any(cents$market_id %in% c("KXRATECUT-BADTEXT", "KXRATECUT-OOB"))
  )
}

search_path <- file.path(fx_dir, "polymarket_search.json")
if (file.exists(search_path)) {
  swapped <- gp_parse_polymarket_events(
    jsonlite::fromJSON(search_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    limit = 10L,
    keywords = c("fed", "fomc", "rate cut")
  )
  swap_p <- swapped$yes_prob[swapped$market_id == "swap-yes"]
  named_p <- swapped$yes_prob[swapped$market_id == "616902"]
  check("Yes price follows the Yes label", length(named_p) == 1L && isTRUE(all.equal(named_p, 0.965)))
  check("Yes is not position zero", length(swap_p) == 1L && isTRUE(all.equal(swap_p, 0.80)))
  check(
    "unlabeled outcome is dropped",
    !any(swapped$market_id %in% c("no-yes-leg", "closed-fed", "election-1"))
  )
}

ag <- gp_crowd_agreement(c(0.40, 0.42), c(0.41, 0.43))
check("crowd agree status", identical(ag$status, "agree"))
check("crowd agree has simple_mean", is.finite(ag$simple_mean))

dg <- gp_crowd_agreement(0.20, 0.80)
check("crowd diverge status", identical(dg$status, "diverge"))

mx <- gp_crowd_agreement(0.40, 0.55)
check("crowd mixed status", identical(mx$status, "mixed"))

ins <- gp_crowd_agreement(numeric(0), 0.5)
check("crowd insufficient one-sided", identical(ins$status, "insufficient"))
check("crowd insufficient no fake mean", !is.finite(ins$simple_mean))

ui <- paste(readLines(file.path(app_dir, "ynow_ui.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
srv <- paste(readLines(file.path(app_dir, "ynow_server.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
glob <- paste(readLines(file.path(app_dir, "global.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
loc <- paste(readLines(file.path(app_dir, "ui_locale.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
auth <- paste(readLines(file.path(app_dir, "auth_account.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

check("global.R sources module", grepl("global_prediction_module.R", glob, fixed = TRUE))
check("standalone sidebar tab", grepl('tabName = "global_prediction"', ui, fixed = TRUE))
check(
  "sidebar markup: ATX then GP then Blue Chip (above dashed separator)",
  {
    m_atx <- regexpr('tabName = "asset_transmission"', ui, fixed = TRUE)
    m_gp <- regexpr('tabName = "global_prediction"', ui, fixed = TRUE)
    m_bc <- regexpr('tabName = "bluechip"', ui, fixed = TRUE)
    m_atx[1] > 0 && m_gp[1] > 0 && m_bc[1] > 0 &&
      m_atx[1] < m_gp[1] && m_gp[1] < m_bc[1]
  }
)
check("lazy host for GP page", grepl('ynow_lazy_host_global_prediction', ui, fixed = TRUE))
check("page UI mounts global_prediction_ui", grepl("global_prediction_ui(", ui, fixed = TRUE))
check("ATX no longer hosts GP subtab", !grepl("ynow_atx_tab_global_prediction", ui, fixed = TRUE))
check("server wires global_prediction_server", grepl("global_prediction_server(", srv, fixed = TRUE))
check("server passes market_mode_rv", grepl("market_mode_rv = market_mode", srv, fixed = TRUE))
check("lazy page key global_prediction", grepl("global_prediction = function()", srv, fixed = TRUE))
check("locale en menu", grepl('menu_global_prediction = "Global Prediction"', loc, fixed = TRUE))
check("locale zh menu", grepl('menu_global_prediction = "全球預測"', loc, fixed = TRUE))
check("locale en boards", grepl('gp_board_economic = "Economic"', loc, fixed = TRUE) &&
        grepl('gp_board_finance = "Finance"', loc, fixed = TRUE) &&
        grepl('gp_board_company = "Company"', loc, fixed = TRUE))
check("locale zh boards", grepl("gp_board_economic", loc, fixed = TRUE) &&
        grepl("gp_board_finance", loc, fixed = TRUE) &&
        grepl("gp_board_company", loc, fixed = TRUE))
check("locale auth gate en", grepl("auth_gate_gp_kicker", loc, fixed = TRUE))
check("locale auth gate zh", grepl("解鎖全球預測", loc, fixed = TRUE))
check("locale drops GP wisdom blurb", !grepl("Wisdom of crowds", loc, fixed = TRUE) &&
        !grepl("群眾智慧", loc, fixed = TRUE))
check("locale drops GP buy-signal blurb", !grepl("gp_page_sub", loc, fixed = TRUE) &&
        !grepl("三大版塊擷取 Kalshi", loc, fixed = TRUE) &&
        !grepl("本頁非投資建議", loc, fixed = TRUE) &&
        !grepl("not App Fair Value and not a buy signal", loc, fixed = TRUE))
check("locale drops GP participation blurb", !grepl("self-selected", loc, fixed = TRUE) &&
        !grepl("自我選擇", loc, fixed = TRUE) &&
        !grepl("不是全體投資人的民意調查", loc, fixed = TRUE))
check("locale drops GP Galton gloss", !grepl("Galton-style", loc, fixed = TRUE) &&
        !grepl("Galton 式", loc, fixed = TRUE))
check("locale drops GP herding caution", !grepl("Herding", loc, fixed = TRUE) &&
        !grepl("羊群", loc, fixed = TRUE))
check("locale keeps GP mean label", grepl('gp_crowd_simple_mean = "Simple mean:"', loc, fixed = TRUE) &&
        grepl('gp_crowd_simple_mean = "兩市簡單平均："', loc, fixed = TRUE))
check("locale feex venue name", grepl("gp_venue_feex = \"Future Events Exchange\"", loc, fixed = TRUE) &&
        grepl("gp_venue_feex = \"未來事件交易所\"", loc, fixed = TRUE))
check("gate layout includes gp", grepl(
  'c("lab", "checklist", "alerts", "atx", "gp")',
  auth,
  fixed = TRUE
))
check(
  "promo features include gp",
  grepl('ynow_gate_demo_features(), "gp"', auth, fixed = TRUE) ||
    grepl('unique(c(ynow_gate_demo_features(), "gp"))', auth, fixed = TRUE)
)
check("page gate uses feature gp", grepl('feature = "gp"', ui, fixed = TRUE))
check("GP page has no disclaimer paragraphs", !grepl("ynow_gp_page_sub", ui, fixed = TRUE) &&
        !grepl("ynow_gp_lead", ui, fixed = TRUE) &&
        !grepl("ynow_gp_context", ui, fixed = TRUE) &&
        !grepl("ynow_gp_caution", ui, fixed = TRUE) &&
        !grepl("ynow_gp_participation", ui, fixed = TRUE))
check("applyUiLocale gp page title", grepl("ynow_gp_page_title", ui, fixed = TRUE))
check("guest lock map includes GP", grepl("global_prediction:true", ui, fixed = TRUE) ||
        grepl("global_prediction: true", ui, fixed = TRUE))
check(
  "GP page hides global Ticker / Yahoo industry chrome",
  grepl("input.sidebar_tabs != 'global_prediction'", ui, fixed = TRUE) &&
    grepl("ynow-stock-chrome", ui, fixed = TRUE) &&
    grepl("ynow_industry_info_yahoo", ui, fixed = TRUE)
)

# ---- Freshness / crawl policy ----------------------------------------------
pol <- gp_crawl_policy()
check("policy quote TTL minutes-scale", is.finite(pol$quote_ttl_sec) && pol$quote_ttl_sec <= 15L * 60L)
check("policy discovery TTL > quote TTL", pol$discovery_ttl_sec > pol$quote_ttl_sec)
check("policy hard triggers listed", all(c("tab_open", "tab_focus", "mode_switch", "manual_refresh") %in% pol$hard_triggers))
check("policy fail_closed", isTRUE(pol$fail_closed))
check("policy never invent probs", isFALSE(pol$invent_probs))
check("policy fast cache tier", identical(pol$cache_tier, "fast"))
check("hard trigger helper", isTRUE(gp_is_hard_trigger("mode_switch")) && isFALSE(gp_is_hard_trigger("periodic_visible")))

live <- .gp_quote_row(
  venue = "kalshi", theme_id = "fed_rates", market_id = "LIVE-1",
  title = "Will the Fed cut rates?", yes_prob = 0.4,
  expires_at = "2099-01-01T00:00:00Z", raw_status = "active", breadth_tier = 1L
)
dead_status <- .gp_quote_row(
  venue = "kalshi", theme_id = "fed_rates", market_id = "DEAD-S",
  title = "Settled Fed cut", yes_prob = 0.9,
  expires_at = "2099-01-01T00:00:00Z", raw_status = "settled", breadth_tier = 1L
)
dead_time <- .gp_quote_row(
  venue = "polymarket", theme_id = "fed_rates", market_id = "DEAD-T",
  title = "Past FOMC window", yes_prob = 0.5,
  expires_at = "2020-01-01T00:00:00Z", raw_status = "open", breadth_tier = 1L
)
cpi_live <- .gp_quote_row(
  venue = "polymarket", theme_id = "fed_rates", market_id = "CPI-1",
  title = "Will US CPI print above 3%?", yes_prob = 0.55,
  expires_at = "2099-06-01T00:00:00Z", raw_status = "open", breadth_tier = 1L
)
mixed <- rbind(live, dead_status, dead_time, cpi_live)
filtered <- gp_filter_live_quotes(mixed)
check("filter drops settled status", !any(filtered$market_id == "DEAD-S"))
check("filter drops past expires_at", !any(filtered$market_id == "DEAD-T"))
check("filter keeps live", any(filtered$market_id == "LIVE-1"))

reclass <- gp_reclassify_quotes(mixed)
check("reclassify drops expired", !any(reclass$market_id %in% c("DEAD-S", "DEAD-T")))
check(
  "reclassify names themes from the proposition text",
  {
    fed <- reclass[reclass$market_id == "LIVE-1", , drop = FALSE]
    cpi <- reclass[reclass$market_id == "CPI-1", , drop = FALSE]
    nrow(fed) == 1L && nrow(cpi) == 1L &&
      identical(as.character(fed$theme_id[[1]]), "will-the-fed-cut-rates") &&
      identical(as.character(cpi$theme_id[[1]]), "will-us-cpi-print-above-3") &&
      !identical(fed$theme_id[[1]], cpi$theme_id[[1]])
  }
)
fomc_k <- .gp_quote_row(
  venue = "kalshi", theme_id = "fed_rates", market_id = "FOMC-K",
  title = "25 bps cut", yes_prob = 0.42,
  expires_at = "2099-01-01T00:00:00Z", raw_status = "active",
  event_title = "FOMC December"
)
fomc_p <- .gp_quote_row(
  venue = "polymarket", theme_id = "inflation_cpi", market_id = "FOMC-P",
  title = "No change", yes_prob = 0.40,
  expires_at = "2099-01-01T00:00:00Z", raw_status = "open",
  event_title = "FOMC December"
)
oil_p <- .gp_quote_row(
  venue = "polymarket", theme_id = "energy_commod", market_id = "OIL-1",
  title = "WTI above 80", yes_prob = 0.33,
  expires_at = "2099-01-01T00:00:00Z", raw_status = "open",
  event_title = "WTI crude monthly"
)
dyn_pairs <- gp_crawl_theme_pairs(fomc_k, rbind(fomc_p, oil_p))
dyn_labels <- vapply(dyn_pairs, function(pr) .gp_chr(pr$label), character(1))
check(
  "crawl themes appear only for fetched events and use those titles",
  length(dyn_pairs) == 2L &&
    all(c("FOMC December", "WTI crude monthly") %in% dyn_labels) &&
    !any(grepl("Fed / policy", dyn_labels, fixed = TRUE)) &&
    !any(vapply(dyn_pairs, function(pr) "label_key" %in% names(pr), logical(1)))
)
fomc_pr <- Filter(function(pr) identical(pr$label, "FOMC December"), dyn_pairs)[[1]]
check(
  "same crawl title merges Kalshi and Polymarket onto one card",
  nrow(fomc_pr$kalshi) == 1L && nrow(fomc_pr$polymarket) == 1L &&
    identical(fomc_pr$theme_id, "fomc-december")
)
check(
  "no crawl quotes means no theme cards",
  length(gp_crawl_theme_pairs(.gp_empty_quote(), .gp_empty_quote())) == 0L
)
dyn_html <- paste(as.character(.gp_theme_row_ui(fomc_pr, locale = "zh-TW", board = "economic")), collapse = "\n")
check(
  "theme heading is the crawl title in both locales",
  grepl(">FOMC December<", dyn_html, fixed = TRUE) &&
    !grepl("Fed／政策利率", dyn_html, fixed = TRUE) &&
    !grepl("gp_theme_fed_rates", dyn_html, fixed = TRUE)
)

# Stamped TTL cache: fresh hit, then expire, then invalidate.
if (exists(".ynow_fast_cache", inherits = FALSE) || exists(".ynow_fast_cache", inherits = TRUE)) {
  k <- .gp_cache_key("test", "ttl", "quote")
  payload <- list(ok = TRUE, quotes = live, error = NULL)
  check("cache key is cachem-safe", grepl("^[a-z0-9]+$", k))
  .gp_cache_set_fresh(k, payload, layer = "quote")
  hit <- .gp_cache_get_fresh(k, ttl_sec = 600L)
  check("TTL fresh hit", is.list(hit) && isTRUE(hit$ok))
  # Force-stale by rewriting cached_at into the past.
  .gp_cache_set(k, list(cached_at = Sys.time() - 9999, layer = "quote", value = payload))
  miss <- .gp_cache_get_fresh(k, ttl_sec = 60L)
  check("TTL expired miss", is.null(miss))
  .gp_cache_set_fresh(k, payload, layer = "quote")
  n_rm <- gp_invalidate_crawl_cache()
  check("invalidate removes gp keys", is.numeric(n_rm) && n_rm >= 1L)
  check("invalidate leaves key missing", is.null(.gp_cache_get_fresh(k, 600L)))
  # Legacy unstamped payloads must not stick forever.
  .gp_cache_set(k, payload)
  check("legacy unstamped treated as miss", is.null(.gp_cache_get_fresh(k, 600L)))
} else {
  check("TTL cache skipped (no cachem)", TRUE)
}

# ---- Line-chart history parsers (honest empty; native plotly) -------------
k_hist_path <- file.path(fx_dir, "kalshi_candlesticks.json")
p_hist_path <- file.path(fx_dir, "polymarket_prices_history.json")
check("kalshi candlestick fixture present", file.exists(k_hist_path))
check("polymarket history fixture present", file.exists(p_hist_path))
if (file.exists(k_hist_path)) {
  ks <- gp_parse_kalshi_candlesticks(
    jsonlite::fromJSON(k_hist_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    market_id = "KXRATECUT-26DEC31",
    title = "Fed rate cuts"
  )
  check("kalshi candlesticks parse rows", is.data.frame(ks) && nrow(ks) >= 2L)
  check(
    "kalshi candlesticks yes_prob in [0,1]",
    all(is.finite(ks$yes_prob) & ks$yes_prob >= 0 & ks$yes_prob <= 1)
  )
  check("kalshi candlesticks ordered by ts", !is.unsorted(as.numeric(ks$ts)))
  check(
    "kalshi candlesticks empty fail-closed",
    nrow(gp_parse_kalshi_candlesticks(list(), "fed_rates", "X", "t")) == 0L
  )
}
if (file.exists(p_hist_path)) {
  ps <- gp_parse_polymarket_history(
    jsonlite::fromJSON(p_hist_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    market_id = "616902",
    title = "Recession"
  )
  check("polymarket history parse rows", is.data.frame(ps) && nrow(ps) >= 2L)
  check(
    "polymarket history yes_prob in [0,1]",
    all(is.finite(ps$yes_prob) & ps$yes_prob >= 0 & ps$yes_prob <= 1)
  )
  check(
    "polymarket history empty fail-closed",
    nrow(gp_parse_polymarket_history(list(), "fed_rates", "X", "t")) == 0L
  )
}

empty_chart <- gp_build_line_chart(.gp_empty_series(), locale = "en")
empty_html <- paste(as.character(empty_chart), collapse = "\n")
check(
  "line chart honest empty when no series",
  grepl("ynow-gp-chart-empty", empty_html, fixed = TRUE) ||
    grepl("ynow-gp-empty", empty_html, fixed = TRUE)
)

if (file.exists(k_hist_path) && file.exists(p_hist_path)) {
  ks2 <- gp_parse_kalshi_candlesticks(
    jsonlite::fromJSON(k_hist_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    market_id = "KXRATECUT-26DEC31",
    title = "Fed rate cuts"
  )
  ps2 <- gp_parse_polymarket_history(
    jsonlite::fromJSON(p_hist_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    market_id = "616902",
    title = "Recession"
  )
  chart <- gp_build_line_chart(ks2, locale = "en")
  chart_html <- paste(as.character(chart), collapse = "\n")
  check(
    "line chart widget for real series",
    grepl("ynow-gp-chart-widget", chart_html, fixed = TRUE) ||
      grepl("plotly", chart_html, ignore.case = TRUE)
  )
  check(
    "single-outcome chart marks outcome count 1",
    grepl("ynow-gp-market-chart-widget", chart_html, fixed = TRUE) &&
      grepl('data-outcome-count="1"', chart_html, fixed = TRUE) &&
      grepl("ynow-gp-single-outcome", chart_html, fixed = TRUE)
  )
  # Distinct propositions → separate charts in a 3-up grid (not venue columns).
  combined <- rbind(ks2, ps2)
  split_n <- length(gp_split_series_by_market(combined))
  check("split series yields one frame per market", identical(split_n, 2L))
  stacked <- gp_build_theme_market_charts(combined, locale = "en")
  stacked_html <- paste(as.character(stacked), collapse = "\n")
  n_prop_charts <- length(gregexpr("ynow-gp-prop-chart", stacked_html, fixed = TRUE)[[1]])
  check(
    "distinct props → multi charts in 3-up grid",
    grepl("ynow-gp-chart-grid", stacked_html, fixed = TRUE) &&
      isTRUE(n_prop_charts >= 2L)
  )
}

# Same proposition / different answers → one multi-line chart.
ts_base <- as.POSIXct("2026-01-01", tz = "UTC") + (0:4) * 86400
mk_series <- function(venue, market_id, title, probs) {
  data.frame(
    venue = venue,
    theme_id = "us_mega",
    market_id = market_id,
    title = title,
    ts = ts_base,
    yes_prob = probs,
    stringsAsFactors = FALSE
  )
}
apple_a <- mk_series(
  "polymarket", "m_aapl_200", "Will Apple (AAPL) hit $200?",
  c(0.40, 0.42, 0.45, 0.44, 0.48)
)
apple_b <- mk_series(
  "polymarket", "m_aapl_250", "Will Apple (AAPL) hit $250?",
  c(0.20, 0.22, 0.25, 0.24, 0.28)
)
apple_combo <- rbind(apple_a, apple_b)
apple_meta <- data.frame(
  venue = c("polymarket", "polymarket"),
  theme_id = c("us_mega", "us_mega"),
  market_id = c("m_aapl_200", "m_aapl_250"),
  title = c("Will Apple (AAPL) hit $200?", "Will Apple (AAPL) hit $250?"),
  yes_prob = c(0.48, 0.28),
  url = c(
    "https://polymarket.com/event/apple-price-targets",
    "https://polymarket.com/event/apple-price-targets"
  ),
  series_ticker = c(NA_character_, NA_character_),
  stringsAsFactors = FALSE
)
apple_meta$prop_stem <- vapply(apple_meta$title, gp_proposition_stem, character(1))
apple_meta$prop_key <- vapply(seq_len(nrow(apple_meta)), function(i) {
  gp_proposition_key(
    apple_meta$title[[i]],
    venue = apple_meta$venue[[i]],
    market_id = apple_meta$market_id[[i]],
    url = apple_meta$url[[i]]
  )
}, character(1))
apple_meta$company_key <- vapply(apple_meta$title, gp_extract_company_key, character(1))
apple_meta$prop_key <- gp_cluster_proposition_keys(apple_meta$prop_key, apple_meta$prop_stem)
check(
  "same poly event slug shares proposition key",
  identical(apple_meta$prop_key[[1]], apple_meta$prop_key[[2]])
)
check("apple titles extract company key", identical(apple_meta$company_key[[1]], "apple"))
prop_groups <- gp_group_series_by_proposition(apple_combo, apple_meta)
check("same proposition groups into one multi-line bucket", identical(length(prop_groups), 1L))
multi_chart <- gp_build_line_chart(
  prop_groups[[1]]$series,
  locale = "en",
  prop_label = prop_groups[[1]]$prop_label
)
multi_html <- paste(as.character(multi_chart), collapse = "\n")
check(
  "multi-answer proposition → multi-line chart",
  grepl("ynow-gp-multi-outcome", multi_html, fixed = TRUE) &&
    grepl('data-outcome-count="2"', multi_html, fixed = TRUE) &&
    grepl("ynow-gp-chart-legend", multi_html, fixed = TRUE)
)
grid_html <- paste(as.character(
  gp_build_theme_market_charts(apple_combo, locale = "en", meta = apple_meta)
), collapse = "\n")
check(
  "same prop grid has one chart cell",
  grepl("ynow-gp-chart-grid", grid_html, fixed = TRUE) &&
    length(gregexpr("ynow-gp-prop-chart", grid_html, fixed = TRUE)[[1]]) == 1L
)
# Distinct props under same company → company block with several charts.
nvda_a <- mk_series(
  "kalshi", "KXNVDA-EARN", "Will NVIDIA (NVDA) beat earnings?",
  c(0.55, 0.56, 0.58, 0.57, 0.60)
)
nvda_b <- mk_series(
  "polymarket", "m_nvda_price", "Will NVIDIA (NVDA) hit $200?",
  c(0.30, 0.32, 0.31, 0.35, 0.34)
)
co_series <- rbind(apple_a, apple_b, nvda_a, nvda_b)
co_pair <- list(
  theme_id = "us_mega",
  kalshi = data.frame(
    venue = "kalshi", theme_id = "us_mega", market_id = "KXNVDA-EARN",
    title = "Will NVIDIA (NVDA) beat earnings?", yes_prob = 0.60,
    url = NA_character_, series_ticker = "KXNVDA",
    stringsAsFactors = FALSE
  ),
  polymarket = data.frame(
    venue = c("polymarket", "polymarket", "polymarket"),
    theme_id = "us_mega",
    market_id = c("m_aapl_200", "m_aapl_250", "m_nvda_price"),
    title = c(
      "Will Apple (AAPL) hit $200?",
      "Will Apple (AAPL) hit $250?",
      "Will NVIDIA (NVDA) hit $200?"
    ),
    yes_prob = c(0.48, 0.28, 0.34),
    url = c(
      "https://polymarket.com/event/apple-price-targets",
      "https://polymarket.com/event/apple-price-targets",
      "https://polymarket.com/event/nvidia-price"
    ),
    series_ticker = c(NA_character_, NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )
)
co_pairs <- gp_company_theme_pairs(
  co_pair$kalshi,
  co_pair$polymarket
)
check(
  "company board builds one Economic-style theme pair per company",
  length(co_pairs) >= 2L &&
    any(vapply(co_pairs, function(pr) identical(pr$theme_id, "apple"), logical(1))) &&
    any(vapply(co_pairs, function(pr) identical(pr$theme_id, "nvidia"), logical(1)))
)
apple_pr <- Filter(function(pr) identical(pr$theme_id, "apple"), co_pairs)[[1]]
apple_ids <- unique(c(apple_pr$kalshi$market_id, apple_pr$polymarket$market_id))
apple_pr$series <- co_series[co_series$market_id %in% apple_ids, , drop = FALSE]
co_html <- paste(as.character(.gp_theme_row_ui(apple_pr, locale = "en", board = "company")), collapse = "\n")
check(
  "company theme row uses Economic chart grid, not venue columns",
  grepl("ynow-gp-theme", co_html, fixed = TRUE) &&
    grepl("ynow-gp-chart-grid", co_html, fixed = TRUE) &&
    !grepl("ynow-gp-venue-split", co_html, fixed = TRUE) &&
    !grepl("ynow-gp-company-blocks", co_html, fixed = TRUE)
)
check(
  "company theme title is the company name",
  identical(.gp_chr(apple_pr$label), "Apple") &&
    grepl(">Apple<", co_html, fixed = TRUE)
)
check(
  "company title prefers the company token over a longer alias",
  identical(
    gp_company_label_from_quotes("openai", data.frame(
      title = "Will OpenAI hire Jony Ive?",
      event_title = "OpenAI and Jony Ive",
      stringsAsFactors = FALSE
    )),
    "OpenAI"
  ) &&
    identical(
      gp_company_label_from_quotes("spacex", data.frame(
        title = "Will SpaceX launch Starship in March?",
        event_title = "SpaceX Starship",
        stringsAsFactors = FALSE
      )),
      "SpaceX"
    )
)
cloud_terms <- gp_company_cloud_terms(co_pairs)
cloud_labs <- tolower(cloud_terms$term)
check(
  "company cloud uses loaded company names only",
  identical(sort(cloud_labs), c("apple", "nvidia")) &&
    all(cloud_terms$kind == "name")
)
apple_target <- cloud_terms$theme_id[tolower(cloud_terms$term) == "apple"][[1]]
nvda_target <- cloud_terms$theme_id[tolower(cloud_terms$term) == "nvidia"][[1]]
check(
  "company cloud name points at that company's chart",
  identical(apple_target, "ynow_gp_theme_apple") &&
    identical(nvda_target, "ynow_gp_theme_nvidia")
)
shared_a <- gp_company_theme_pairs(
  data.frame(
    venue = "kalshi", theme_id = "x", market_id = "KXAPPLE-ROBOT",
    title = "Will Apple ship a robotaxi?",
    yes_prob = 0.4, series_ticker = NA_character_, event_title = NA_character_,
    stringsAsFactors = FALSE
  ),
  .gp_empty_quote()
)
shared_b <- gp_company_theme_pairs(
  data.frame(
    venue = "kalshi", theme_id = "x", market_id = "KXNVDA-ROBOT",
    title = "Will NVIDIA ship a robotaxi?",
    yes_prob = 0.4, series_ticker = NA_character_, event_title = NA_character_,
    stringsAsFactors = FALSE
  ),
  .gp_empty_quote()
)
shared_terms <- gp_company_cloud_terms(c(shared_a, shared_b))
check(
  "shared non-company words stay out of the cloud",
  identical(sort(tolower(shared_terms$term)), c("apple", "nvidia")) &&
    !any(tolower(shared_terms$term) == "robotaxi")
)
name_first <- gp_company_theme_pairs(
  data.frame(
    venue = "kalshi", theme_id = "x", market_id = "KXNVDA-MENTION",
    title = "Will NVIDIA mention Apple earnings?",
    yes_prob = 0.4, series_ticker = NA_character_, event_title = NA_character_,
    company_key = "nvidia",
    stringsAsFactors = FALSE
  ),
  .gp_empty_quote()
)
name_second <- gp_company_theme_pairs(
  data.frame(
    venue = "polymarket", theme_id = "x", market_id = "m_aapl_own",
    title = "Will Apple (AAPL) hit 200?",
    yes_prob = 0.5, series_ticker = NA_character_, event_title = NA_character_,
    company_key = "apple",
    stringsAsFactors = FALSE
  ),
  .gp_empty_quote()
)
name_terms <- gp_company_cloud_terms(c(name_first, name_second))
check(
  "company name jumps to its own chart, not an earlier mention",
  identical(name_terms$theme_id[name_terms$term == "Apple"][[1]], "ynow_gp_theme_apple") &&
    identical(name_terms$theme_id[tolower(name_terms$term) == "nvidia"][[1]], "ynow_gp_theme_nvidia")
)
check(
  "company cloud drops question boilerplate",
  !any(cloud_labs %in% c("will", "hit", "the", "market"))
)
outcome_k <- data.frame(
  venue = "kalshi", theme_id = "x", market_id = "KXWAYMOCITY-SF",
  title = "San Francisco",
  yes_prob = 0.4,
  series_ticker = "KXWAYMOCITY",
  event_title = "Where will Waymo operate?",
  stringsAsFactors = FALSE
)
oc_terms <- gp_company_cloud_terms(gp_company_theme_pairs(outcome_k, .gp_empty_quote()))
oc_labs <- tolower(oc_terms$term)
check(
  "company cloud keeps the company name and drops the outcome",
  identical(oc_labs, "waymo") && !any(oc_terms$term == "San Francisco")
)
date_k <- data.frame(
  venue = "kalshi", theme_id = "x", market_id = "KXAPPLE-DATE",
  title = "Will Apple close on December 31, 2026?",
  yes_prob = 0.4,
  series_ticker = NA_character_,
  event_title = "Apple close date",
  stringsAsFactors = FALSE
)
date_terms <- gp_company_cloud_terms(gp_company_theme_pairs(date_k, .gp_empty_quote()))
check(
  "company cloud drops calendar dates and verbs",
  identical(tolower(date_terms$term), "apple") &&
    !any(grepl("december|2026|close|will", tolower(date_terms$term)))
)
check(
  "company cloud does not dump the event question",
  !any(oc_labs %in% c("will", "where", "operate", "francisco"))
)
raise_k <- data.frame(
  venue = "polymarket", theme_id = "x", market_id = "m_oai_val",
  title = "Will OpenAI raise at a $500B valuation before its IPO?",
  yes_prob = 0.5,
  series_ticker = NA_character_,
  event_title = "OpenAI valuation and IPO",
  stringsAsFactors = FALSE
)
raise_terms <- gp_company_cloud_terms(gp_company_theme_pairs(raise_k, .gp_empty_quote()))
raise_labs <- raise_terms$term
check(
  "company cloud keeps the canonical name and drops template words",
  identical(raise_labs, "OpenAI") &&
    !any(tolower(raise_labs) %in% c("ipo", "valuation", "raise", "will", "500b", "before"))
)
other_k <- data.frame(
  venue = "kalshi", theme_id = "x", market_id = "KXOTHER-1",
  title = "Largest model",
  yes_prob = 0.3,
  series_ticker = NA_character_,
  event_title = "What will the largest model be?",
  stringsAsFactors = FALSE
)
mixed_terms <- gp_company_cloud_terms(c(
  gp_company_theme_pairs(raise_k, .gp_empty_quote()),
  gp_company_theme_pairs(other_k, .gp_empty_quote())
))
check(
  "event-title cards without a company key stay out of the cloud",
  identical(mixed_terms$term, "OpenAI")
)
empty_cloud <- paste(as.character(gp_company_word_cloud_ui(list(), "en")), collapse = "\n")
check(
  "company cloud is honest empty with no markets",
  grepl("ynow-gp-cloud-empty", empty_cloud, fixed = TRUE) &&
    !grepl("ynow-gp-cloud-word", empty_cloud, fixed = TRUE)
)
co_snap <- list(
  board = "company",
  pairs = co_pairs,
  venue_errors = list(kalshi = NULL, polymarket = NULL)
)
co_body <- paste(as.character(gp_prediction_body_ui(co_snap, "en")), collapse = "\n")
pos_cloud <- regexpr("ynow-gp-cloud", co_body, fixed = TRUE)[1]
pos_theme <- regexpr("ynow-gp-theme", co_body, fixed = TRUE)[1]
check(
  "company cloud sits above the first theme chart",
  pos_cloud > 0L && pos_theme > pos_cloud &&
    !grepl("gp_attribution", co_body, fixed = TRUE) &&
    !grepl("Wisdom of crowds", co_body, fixed = TRUE) &&
    grepl("data-term=\"Apple\"", co_body, fixed = TRUE) &&
    grepl("data-target=\"ynow_gp_theme_apple\"", co_body, fixed = TRUE) &&
    grepl("id=\"ynow_gp_theme_apple\"", co_body, fixed = TRUE)
)
check(
  "company name targets that company's chart",
  identical(
    oc_terms$theme_id[tolower(oc_terms$term) == "waymo"][[1]],
    "ynow_gp_theme_waymo"
  )
)
eco_pair <- list(
  theme_id = "fed_rates",
  label_key = "gp_theme_fed_rates",
  kalshi = .gp_empty_quote(),
  polymarket = .gp_empty_quote()
)
eco_body <- paste(as.character(gp_prediction_body_ui(
  list(board = "economic", pairs = list(eco_pair), venue_errors = list()),
  "en"
)), collapse = "\n")
check(
  "economic board does not render the company cloud",
  !grepl("ynow-gp-cloud", eco_body, fixed = TRUE)
)
empty_co <- paste(as.character(gp_prediction_body_ui(
  list(board = "company", pairs = list(), venue_errors = list(kalshi = "empty")),
  "en"
)), collapse = "\n")
pos_empty_cloud <- regexpr("id=\"ynow_gp_company_cloud\"", empty_co, fixed = TRUE)[1]
pos_empty_msg <- regexpr("class=\"ynow-gp-empty\"", empty_co, fixed = TRUE)[1]
check(
  "empty company cloud still sits above the venue message",
  pos_empty_cloud > 0L && pos_empty_msg > pos_empty_cloud
)
check(
  "locale en company cloud",
  grepl('gp_company_cloud_label = "Companies"', loc, fixed = TRUE) &&
    grepl("No company names in the loaded company markets.", loc, fixed = TRUE)
)
check(
  "locale zh company cloud",
  grepl('gp_company_cloud_label = "公司"', loc, fixed = TRUE) &&
    grepl("目前載入的公司市場沒有公司名稱", loc, fixed = TRUE) &&
    grepl('gp_company_cloud_jump = "顯示對應圖表"', loc, fixed = TRUE)
)
check(
  "locale en company cloud jump",
  grepl('gp_company_cloud_jump = "Show the matching chart"', loc, fixed = TRUE)
)
gp_ui_html <- paste(as.character(global_prediction_ui("global_prediction", locale = "en")), collapse = "\n")
check(
  "company cloud click scrolls to the chart anchor",
  grepl("scrollIntoView", gp_ui_html, fixed = TRUE) &&
    grepl("data-target", gp_ui_html, fixed = TRUE) &&
    grepl("behavior: 'smooth'", gp_ui_html, fixed = TRUE)
)
check(
  "proposition key prefers poly event slug",
  identical(
    gp_proposition_key(
      "Will Apple hit $200?",
      venue = "polymarket",
      market_id = "x",
      url = "https://polymarket.com/event/apple-price-targets"
    ),
    "poly:apple-price-targets"
  )
)
check(
  "stem jaccard clusters similar wording",
  {
    keys <- c("stem:apple hit 200", "stem:apple hit 250")
    stems <- c("apple hit 200", "apple hit 250")
    clustered <- gp_cluster_proposition_keys(keys, stems, threshold = 0.4)
    identical(clustered[[1]], clustered[[2]])
  }
)

pair_empty <- list(
  theme_id = "fed_rates",
  kalshi = .gp_empty_quote(),
  polymarket = .gp_empty_quote()
)
attached <- gp_attach_theme_series(pair_empty, use_cache = FALSE)
check(
  "attach series stays empty without quotes",
  is.data.frame(attached$series) && nrow(attached$series) == 0L
)

check("locale en chart empty", grepl('gp_chart_empty = "', loc, fixed = TRUE))
check("locale zh chart empty", grepl("gp_chart_empty", loc, fixed = TRUE) &&
        grepl("時間序列", loc, fixed = TRUE))
check("locale en chart yaxis", grepl('gp_chart_yaxis = "Yes probability"', loc, fixed = TRUE))
check("locale zh chart yaxis", grepl("Yes 機率", loc, fixed = TRUE))
check("locale en last print", grepl('gp_last_print = "Latest prints', loc, fixed = TRUE))
check("locale zh last print", grepl("最新成交", loc, fixed = TRUE))

mod_src <- paste(readLines(file.path(app_dir, "global_prediction_module.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("server wires page_focus", grepl("page_focus", mod_src, fixed = TRUE))
check("server wires periodic invalidateLater", grepl("invalidateLater", mod_src, fixed = TRUE))
check("server hard trigger tab_open", grepl("tab_open", mod_src, fixed = TRUE))
check("module board buttons", grepl("board_economic", mod_src, fixed = TRUE) &&
        grepl("board_finance", mod_src, fixed = TRUE) &&
        grepl("board_company", mod_src, fixed = TRUE))
check("gp_fetch_snapshot accepts board", grepl("board = \"economic\"", mod_src, fixed = TRUE))
check("module uses native plot_ly", grepl("plotly::plot_ly(", mod_src, fixed = TRUE))
check("module avoids ggplotly on GP", !grepl("ggplotly(", mod_src, fixed = TRUE))
check("module attaches theme series", grepl("gp_attach_theme_series(", mod_src, fixed = TRUE))
check("theme UI mounts line chart class", grepl("ynow-gp-chart", mod_src, fixed = TRUE))
check(
  "theme UI uses Economic chart builder for every board including company",
  grepl("gp_build_theme_market_charts(", mod_src, fixed = TRUE) &&
    grepl("gp_company_theme_pairs(", mod_src, fixed = TRUE) &&
    !grepl("gp_build_company_venue_board(", mod_src, fixed = TRUE)
)
check(
  "theme UI drops venue quote list chrome",
  !grepl("ynow-gp-last-print-label", mod_src, fixed = TRUE) &&
    !grepl(".gp_quote_cards(", mod_src, fixed = TRUE) &&
    !grepl("ynow-gp-cols", mod_src, fixed = TRUE)
)
check(
  "module CSS uses 3-column chart grid",
  grepl("grid-template-columns: repeat(3,", mod_src, fixed = TRUE)
)
check(
  "history per venue allows many markets",
  grepl("\\.GP_HISTORY_PER_VENUE <- 6L", mod_src) ||
    grepl(".GP_HISTORY_PER_VENUE <- 6L", mod_src, fixed = TRUE)
)

# ---- Venue-page chart chrome (Kalshi / Polymarket style cues) --------------
kt <- gp_venue_chart_theme("kalshi")
pt <- gp_venue_chart_theme("polymarket")
check("kalshi theme uses brand green line", identical(kt$line, cols$kalshi))
check("polymarket theme uses brand blue line", identical(pt$line, cols$polymarket))
check("venue themes enable soft fill under line", isTRUE(kt$use_fill) && isTRUE(pt$use_fill))
check(
  "module y-axis right + 25%% ticks (venue cue)",
  grepl('side = "right"', mod_src, fixed = TRUE) &&
    grepl("dtick = 25", mod_src, fixed = TRUE)
)
check(
  "module horizontal-only grid (xaxis showgrid FALSE)",
  grepl("showgrid = FALSE", mod_src, fixed = TRUE)
)
check("module chart head Chance chrome", grepl("ynow-gp-chart-chance", mod_src, fixed = TRUE))
check("module venue style data attr", grepl("data-venue-style", mod_src, fixed = TRUE))
check("locale en Chance", grepl('gp_chart_chance = "Chance"', loc, fixed = TRUE))
check("locale zh Chance", grepl('gp_chart_chance = "機率"', loc, fixed = TRUE))
check("locale en source marks", grepl("gp_chart_source_kalshi", loc, fixed = TRUE) &&
        grepl("gp_chart_source_poly", loc, fixed = TRUE))

if (file.exists(k_hist_path)) {
  ks_style <- gp_parse_kalshi_candlesticks(
    jsonlite::fromJSON(k_hist_path, simplifyVector = FALSE),
    theme_id = "fed_rates",
    market_id = "KXRATECUT-26DEC31",
    title = "Fed rate cuts"
  )
  styled <- gp_build_line_chart(ks_style, locale = "en")
  styled_html <- paste(as.character(styled), collapse = "\n")
  check(
    "styled chart exposes venue-style + Chance head",
    grepl('data-venue-style="kalshi"', styled_html, fixed = TRUE) &&
      grepl("ynow-gp-chart-chance", styled_html, fixed = TRUE) &&
      grepl("ynow-gp-chart-head", styled_html, fixed = TRUE)
  )
  long_prop <- paste(
    "Will the Federal Reserve cut interest rates more than twice before",
    "December 31 2026 according to the CME FedWatch midpoint path?"
  )
  check("long prop_label length exceeds old 72 chop", nchar(long_prop) > 72L)
  long_chart <- gp_build_line_chart(ks_style, locale = "en", prop_label = long_prop)
  long_html <- paste(as.character(long_chart), collapse = "\n")
  check(
    "proposition title keeps full text (no 72-char ellipsis chop)",
    grepl(long_prop, long_html, fixed = TRUE) &&
      grepl("ynow-gp-chart-title", long_html, fixed = TRUE) &&
      !grepl(
        "Will the Federal Reserve cut interest rates more than twice before De…",
        long_html,
        fixed = TRUE
      )
  )
  zh_prop <- paste0(
    "聯準會是否會在二〇二六年十二月三十一日前",
    "依 CME FedWatch 中位路徑降息超過兩次？",
    "此命題僅反映群眾隱含機率，不是 Fair Value，也不是買進訊號。"
  )
  check("zh prop_label length exceeds old 72 chop", nchar(zh_prop) > 72L)
  zh_chart <- gp_build_line_chart(ks_style, locale = "zh-TW", prop_label = zh_prop)
  zh_html <- paste(as.character(zh_chart), collapse = "\n")
  check(
    "zh-TW proposition title keeps full text",
    grepl(zh_prop, zh_html, fixed = TRUE)
  )
}
check(
  "GP CSS escapes percent for sprintf",
  grepl(".ynow-gp-chart-widget { width: 100%%; }", mod_src, fixed = TRUE) &&
    grepl("max-width: 100%%;", mod_src, fixed = TRUE) &&
    !grepl("flex-basis: 100%%;", mod_src, fixed = TRUE)
)
check(
  "GP chart title CSS allows wrap (no clip)",
  grepl("ynow-gp-chart-title", mod_src, fixed = TRUE) &&
    grepl("overflow-wrap: break-word", mod_src, fixed = TRUE) &&
    grepl("white-space: normal", mod_src, fixed = TRUE) &&
    !grepl(
      "nchar(title) > 72L",
      mod_src,
      fixed = TRUE
    )
)

ui_mount_ok <- FALSE
ui_mount_err <- NULL
ui_html <- ""
tryCatch({
  ui_tag <- global_prediction_ui("global_prediction", locale = "en")
  ui_html <- as.character(ui_tag)
  ui_mount_ok <- isTRUE(nzchar(ui_html)) &&
    grepl("ynow-gp-dot-kalshi", ui_html, fixed = TRUE) &&
    grepl(cols$kalshi, ui_html, fixed = TRUE) &&
    grepl("ynow-gp-board-btn", ui_html, fixed = TRUE) &&
    grepl("width: 100%;", ui_html, fixed = TRUE)
}, error = function(e) {
  ui_mount_err <<- conditionMessage(e)
})
check(
  "global_prediction_ui mounts without sprintf format error",
  isTRUE(ui_mount_ok) && is.null(ui_mount_err)
)
if (!is.null(ui_mount_err)) {
  cat("  mount error: ", ui_mount_err, "\n", sep = "")
}

if (fail > 0L) {
  cat("FAILED ", fail, " checks\n", sep = "")
  quit(status = 1L)
}
cat("All global prediction checks passed.\n")
