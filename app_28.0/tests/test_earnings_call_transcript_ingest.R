# Earnings-call transcript ingest — source resolve / stub / cache key stability.
# Run: cd app_28.0 && Rscript tests/test_earnings_call_transcript_ingest.R
Sys.setenv(
  YNOW_DEBUG_SKIP_PY = "1",
  YNOW_EC_TRANSCRIPT_STUB = "1",
  YNOW_SA_SCRAPE = "0",
  YNOW_FUGLE_SCRAPE = "0",
  YNOW_FINMOCONF_SCRAPE = "0"
)

app_dir <- if (file.exists("earnings_call_transcript_ingest.R")) {
  normalizePath(".", winslash = "/", mustWork = TRUE)
} else if (file.exists("../earnings_call_transcript_ingest.R")) {
  normalizePath("..", winslash = "/", mustWork = TRUE)
} else {
  stop("Cannot locate earnings_call_transcript_ingest.R")
}
setwd(app_dir)

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

ok <- 0L
bad <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    ok <<- ok + 1L
    message("OK  ", label)
  } else {
    bad <<- bad + 1L
    message("FAIL ", label)
  }
}

# Minimal slow cache for key round-trip.
if (requireNamespace("cachem", quietly = TRUE)) {
  .ynow_slow_cache <<- cachem::cache_mem(max_age = 3600)
}

source("earnings_call_keyword_lexicon.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_transcript_ingest.R", local = TRUE, encoding = "UTF-8")

check("US market detect", identical(ynow_ec_transcript_market("AAPL"), "US"))
check("TW market detect suffix", identical(ynow_ec_transcript_market("2330.TW"), "TW"))
check("TW market detect bare", identical(ynow_ec_transcript_market("2330"), "TW"))

us_plan <- ynow_ec_transcript_source_plan("US")
tw_plan <- ynow_ec_transcript_source_plan("TW")
check("US plan has licensed_api first", {
  identical(us_plan$source_id[[1]], "licensed_api") &&
    identical(us_plan$source_id[[4]], "ir_pdf_html") &&
    identical(tail(us_plan$source_id, 1), "seeking_alpha_html")
})
check("TW plan has fugle first", {
  identical(tw_plan$source_id[[1]], "fugle_earnings_memo") &&
    identical(tw_plan$source_id[[3]], "mops_str_direct") &&
    any(tw_plan$source_id == "company_ir_tw")
})
check("TW plan documents AlphaMemo human outbound", {
  any(tw_plan$source_id == "alphamemo_index" &
        tw_plan$automation == "human_outbound")
})

res_us <- ynow_ec_transcript_resolve_sources("MSFT")
check("resolve US returns sources list", {
  identical(res_us$market, "US") && length(res_us$sources) >= 4L
})
check("resolve marks SA disabled when scrape off", {
  sa <- Filter(function(s) identical(s$source_id, "seeking_alpha_html"), res_us$sources)
  length(sa) == 1L && isFALSE(sa[[1]]$enabled)
})

Sys.unsetenv("YNOW_FMP_API_KEY")
Sys.unsetenv("FMP_API_KEY")
Sys.unsetenv("YNOW_TRANSCRIPT_API_KEY")
res_us2 <- ynow_ec_transcript_resolve_sources("MSFT")
licensed <- Filter(function(s) identical(s$source_id, "licensed_api"), res_us2$sources)
check("licensed_api disabled without key", {
  length(licensed) == 1L && isFALSE(licensed[[1]]$enabled)
})

k1 <- ynow_ec_transcript_cache_key("US", "AAPL", source_id = "licensed_api", published = "2024-01-01")
k2 <- ynow_ec_transcript_cache_key("US", "AAPL", source_id = "licensed_api", published = "2024-01-01")
k3 <- ynow_ec_transcript_cache_key("US", "AAPL", source_id = "sec_8k", published = "2024-01-01")
check("cache key stable for identical inputs", identical(k1, k2) && nzchar(k1))
check("cache key differs by source_id", !identical(k1, k3))

stub <- ynow_ec_transcript_ingest("AAPL")
check("stub ingest ok with transcript_text", {
  isTRUE(stub$ok) && nzchar(stub$transcript_text) && identical(stub$market, "US")
})
stub_tw <- ynow_ec_transcript_ingest("2330.TW")
check("stub TW ingest ok", {
  isTRUE(stub_tw$ok) && identical(stub_tw$market, "TW") &&
    grepl("法說", stub_tw$transcript_text, fixed = TRUE)
})

srcs <- ynow_ec_transcript_to_fni_sources(stub, period = "2024Q3", language = "en")
check("fni sources from stub", {
  length(srcs) == 1L && identical(srcs[[1]]$kind, "catalog") &&
    nzchar(srcs[[1]]$text)
})

# Cache round-trip with stub off but injecting via set.
Sys.setenv(YNOW_EC_TRANSCRIPT_STUB = "0")
pkg <- list(
  ok = TRUE,
  status = "ok",
  market = "US",
  ticker = "TEST",
  source_id = "licensed_api",
  transcript_text = "Backlog rose. CapEx guidance confident.",
  excerpt = "Backlog rose.",
  cache_hit = FALSE,
  plan_version = .YNOW_EC_TRANSCRIPT_PLAN_VERSION
)
ck <- ynow_ec_transcript_cache_key("US", "TEST", source_id = "latest")
.ynow_ec_ti_cache_set(ck, pkg)
got <- .ynow_ec_ti_cache_get(ck)
check("slow cache set/get package", {
  is.list(got) && isTRUE(got$ok) && grepl("Backlog", got$transcript_text, fixed = TRUE)
})
Sys.setenv(YNOW_EC_TRANSCRIPT_STUB = "1")

message(sprintf("\nPassed %d, Failed %d", ok, bad))
if (bad > 0L) quit(status = 1L)
