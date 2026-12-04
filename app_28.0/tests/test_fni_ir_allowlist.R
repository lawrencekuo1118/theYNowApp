# FNI IR allow-list / MOPS STR direct — gates, no generic crawl, licensed stays first.
# Run: cd app_28.0 && Rscript tests/test_fni_ir_allowlist.R
Sys.setenv(
  YNOW_DEBUG_SKIP_PY = "1",
  YNOW_SA_SCRAPE = "0",
  YNOW_FUGLE_SCRAPE = "0",
  YNOW_FINMOCONF_SCRAPE = "0",
  YNOW_FNI_IR_FETCH = "1",
  YNOW_EC_TRANSCRIPT_STUB = "0"
)

app_dir <- if (file.exists("fni_ir_allowlist.R")) {
  normalizePath(".", winslash = "/", mustWork = TRUE)
} else if (file.exists("../fni_ir_allowlist.R")) {
  normalizePath("..", winslash = "/", mustWork = TRUE)
} else {
  stop("Cannot locate fni_ir_allowlist.R")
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

fix_html <- file.path(app_dir, "tests/fixtures/fni_ir_transcript.html")
fix_allow <- file.path(app_dir, "tests/fixtures/fni_ir_robots_allow.txt")
fix_deny <- file.path(app_dir, "tests/fixtures/fni_ir_robots_disallow.txt")
fix_mops <- file.path(app_dir, "tests/fixtures/fni_mops_str_text.txt")
robots_allow <- paste(readLines(fix_allow, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
robots_deny <- paste(readLines(fix_deny, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
html_body <- paste(readLines(fix_html, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
mops_text <- paste(readLines(fix_mops, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

source("fni_ir_allowlist.R", local = TRUE, encoding = "UTF-8")
source("seeking_alpha_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_keyword_lexicon.R", local = TRUE, encoding = "UTF-8")
source("us_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("tw_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_transcript_ingest.R", local = TRUE, encoding = "UTF-8")

ynow_fni_allowlist_reset()
ynow_fni_known_urls_reset()
ynow_fni_rate_reset()
live_hits <- 0L
options(ynow.fni.http_get = function(url) {
  live_hits <<- live_hits + 1L
  stop(paste("live http not allowed in this test:", url))
})
on.exit({
  options(ynow.fni.http_get = NULL)
  Sys.unsetenv("YNOW_FNI_ROBOTS_FIXTURE")
  Sys.unsetenv("YNOW_FNI_HTML_FIXTURE")
  Sys.unsetenv("YNOW_FNI_PDF_TEXT_FIXTURE")
  Sys.unsetenv("YNOW_FNI_IR_TICKER")
  Sys.unsetenv("YNOW_FNI_IR_URL")
  Sys.unsetenv("YNOW_FNI_MOPS_STR_TICKER")
  Sys.unsetenv("YNOW_FNI_MOPS_STR_URL")
  Sys.unsetenv("YNOW_FMP_API_KEY")
  Sys.unsetenv("FMP_API_KEY")
  Sys.unsetenv("YNOW_TRANSCRIPT_API_KEY")
  ynow_fni_allowlist_reset()
  ynow_fni_known_urls_reset()
}, add = TRUE)

pol <- ynow_fni_pdf_text_layer_policy()
check("pdf policy is text-layer only", {
  identical(pol$policy, "text_layer_only") &&
    identical(pol$ocr, "forbidden") &&
    identical(pol$on_empty, "pdf_image_only") &&
    identical(pol$llm, "forbidden")
})

us_plan <- ynow_ec_transcript_source_plan("US")
tw_plan <- ynow_ec_transcript_source_plan("TW")
check("US plan keeps licensed_api first and slots ir_pdf_html before SA", {
  identical(us_plan$source_id, c(
    "licensed_api", "sec_8k", "company_ir", "ir_pdf_html", "seeking_alpha_html"
  ))
})
check("TW plan slots mops_str_direct and company_ir_tw", {
  identical(tw_plan$source_id, c(
    "fugle_earnings_memo", "finmoconf_presentation_pdf", "mops_str_direct",
    "company_ir_tw", "alphamemo_index", "seeking_alpha_html"
  )) &&
    identical(tw_plan$tos_class[[3]], "official_public") &&
    identical(tw_plan$automation[[4]], "human_outbound")
})

res0 <- ynow_ec_transcript_resolve_sources("MSFT")
ir0 <- Filter(function(s) identical(s$source_id, "ir_pdf_html"), res0$sources)[[1]]
co0 <- Filter(function(s) identical(s$source_id, "company_ir"), res0$sources)[[1]]
lic0 <- Filter(function(s) identical(s$source_id, "licensed_api"), res0$sources)[[1]]
check("ir_pdf_html stays disabled without a known URL", {
  isFALSE(ir0$enabled) && identical(ir0$gate, "known_url_missing")
})
check("company_ir stays human outbound", {
  isTRUE(co0$enabled) && identical(co0$gate, "human_outbound_only")
})
check("licensed_api disabled without a key", isFALSE(lic0$enabled) && identical(lic0$gate, "api_key_missing"))

blocked <- ynow_fni_ir_pdf_html_fetch(
  "MSFT",
  url = "https://evil.example/static/transcripts/q.html",
  html = html_body,
  robots_txt = robots_allow
)
check("unknown host is not fetched", {
  live_hits == 0L && isFALSE(blocked$ok) &&
    identical(blocked$failure_mode, "robots_or_tos_block") &&
    isTRUE(blocked$human_outbound) &&
    identical(blocked$fetched_document, FALSE) &&
    !nzchar(blocked$transcript_text %||% "")
})

ynow_fni_allowlist_register(
  "ir-fixture.example", "/static/transcripts/",
  market = "US", source_id = "ir_pdf_html", tos_class = "robots_allow"
)
deny <- ynow_fni_ir_pdf_html_fetch(
  "MSFT",
  url = "https://ir-fixture.example/static/transcripts/q.html",
  html = html_body,
  robots_txt = robots_deny
)
check("robots disallow keeps human outbound and skips the document", {
  live_hits == 0L && isFALSE(deny$ok) &&
    identical(deny$failure_mode, "robots_or_tos_block") &&
    isTRUE(deny$human_outbound) &&
    identical(deny$automation, "human_outbound") &&
    grepl("ir-fixture.example", deny$outbound_url %||% "", fixed = TRUE) &&
    !nzchar(deny$transcript_text %||% "")
})

got <- ynow_fni_ir_pdf_html_fetch(
  "MSFT",
  url = "https://ir-fixture.example/static/transcripts/q.html",
  html = html_body,
  robots_txt = robots_allow
)
check("allow-listed HTML body is kept and scripts are dropped", {
  isTRUE(got$ok) && identical(got$source_id, "ir_pdf_html") &&
    identical(got$tos_class, "robots_allow") &&
    grepl("Question-and-Answer Session", got$transcript_text, fixed = TRUE) &&
    grepl("CEO:", got$transcript_text, fixed = TRUE) &&
    !grepl("do-not-keep", got$transcript_text, fixed = TRUE) &&
    isTRUE(got$fetched_document) &&
    isTRUE(got$gates[[1]]$pass) && identical(got$gates[[3]]$detail, "robots_allow")
})

empty_html <- ynow_fni_ir_pdf_html_fetch(
  "MSFT",
  url = "https://ir-fixture.example/static/transcripts/empty.html",
  html = "<html><script>only</script><style>.x{}</style></html>",
  robots_txt = robots_allow
)
check("HTML with no text is parse_empty", identical(empty_html$failure_mode, "parse_empty"))

img <- ynow_fni_mops_str_direct_fetch(
  "2330",
  url = "https://doc.twse.com.tw/nas/STR/233020261104M001.pdf",
  pdf_text = "",
  robots_txt = robots_allow
)
check("empty PDF text layer is pdf_image_only", {
  identical(img$failure_mode, "pdf_image_only") &&
    isTRUE(img$human_outbound) &&
    identical(img$pdf_policy$ocr, "forbidden") &&
    !nzchar(img$transcript_text %||% "")
})

http429 <- ynow_fni_mops_str_direct_fetch(
  "2330",
  url = "https://doc.twse.com.tw/nas/STR/233020261104M001.pdf",
  pdf_text = mops_text,
  robots_txt = robots_allow,
  http_status = 429L
)
check("HTTP 429 is rate_limited", identical(http429$failure_mode, "rate_limited"))

mops <- ynow_fni_mops_str_direct_fetch(
  "2330.TW",
  url = "https://mopsov.twse.com.tw/nas/STR/233020261104M001.pdf",
  pdf_text = mops_text,
  robots_txt = robots_allow
)
check("mopsov STR URL rewrites to doc.twse and keeps 法說 text", {
  isTRUE(mops$ok) && identical(mops$source_id, "mops_str_direct") &&
    identical(mops$tos_class, "official_public") &&
    grepl("https://doc.twse.com.tw/nas/STR/233020261104M001.pdf", mops$url, fixed = TRUE) &&
    grepl("問答", mops$transcript_text, fixed = TRUE) &&
    identical(mops$published, "2026-11-04")
})

ynow_fni_register_known_url("MSFT", "https://evil.example/static/transcripts/q.html", "ir_pdf_html")
res_bad <- ynow_ec_transcript_resolve_sources("MSFT")
ir_bad <- Filter(function(s) identical(s$source_id, "ir_pdf_html"), res_bad$sources)[[1]]
co_bad <- Filter(function(s) identical(s$source_id, "company_ir"), res_bad$sources)[[1]]
check("known URL on a non-allow-listed host stays blocked", {
  isFALSE(ir_bad$enabled) && identical(ir_bad$gate, "robots_or_tos_block") &&
    identical(co_bad$gate, "human_outbound_only")
})
ynow_fni_known_urls_reset()
ynow_fni_register_known_url(
  "MSFT", "https://ir-fixture.example/static/transcripts/q.html", "ir_pdf_html"
)
res_ok <- ynow_ec_transcript_resolve_sources("MSFT")
ir_ok <- Filter(function(s) identical(s$source_id, "ir_pdf_html"), res_ok$sources)[[1]]
check("allow-listed known URL is pending robots", {
  isTRUE(ir_ok$enabled) && identical(ir_ok$gate, "allowlisted_pending_robots")
})

# Licensed key still wins over a fuller allow-listed IR body.
Sys.setenv(YNOW_FMP_API_KEY = "test-key-not-a-secret")
.ynow_us_ec_from_fmp <- function(ticker, api_key) {
  list(
    ok = TRUE,
    status = "ok",
    source_id = "licensed_api",
    credibility = "management",
    transcript_text = "Licensed transcript. Question-and-Answer Session. Backlog $1.0 billion.",
    excerpt = "Licensed transcript.",
    backlog = NA_real_,
    bookings = NA_real_,
    capex = NA_real_,
    title = "licensed",
    url = "https://financialmodelingprep.com/stub",
    published = "2026-02-01"
  )
}
Sys.setenv(
  YNOW_FNI_HTML_FIXTURE = fix_html,
  YNOW_FNI_ROBOTS_FIXTURE = fix_allow
)
lic <- ynow_us_earnings_call_fetch("MSFT")
check("licensed API stays ahead of allow-listed IR", {
  identical(lic$source_id, "licensed_api") &&
    identical(lic$tos_class, "licensed") &&
    grepl("Licensed transcript", lic$transcript_text %||% "", fixed = TRUE) &&
    live_hits == 0L
})
Sys.unsetenv("YNOW_FMP_API_KEY")
Sys.unsetenv("FMP_API_KEY")
Sys.unsetenv("YNOW_TRANSCRIPT_API_KEY")

cached_fetch_sec_report_notes <- function(ticker, form = "8-K", max_chars = 4000L) {
  list(
    ok = TRUE,
    form = "8-K",
    filing_date = "2026-02-02",
    short_names = "Item 2.02 Results of Operations",
    urls = "https://www.sec.gov/Archives/edgar/data/0/ex99.htm",
    full_texts = "Item 2.02 cover. CapEx of $0.4 billion."
  )
}
cover <- ynow_us_earnings_call_fetch("MSFT")
check("8-K cover yields to fuller allow-listed IR", {
  identical(cover$source_id, "ir_pdf_html") &&
    isTRUE(cover$sec_cover_deferred) &&
    grepl("Question-and-Answer Session", cover$transcript_text %||% "", fixed = TRUE) &&
    !grepl("Item 2.02 cover", cover$transcript_text %||% "", fixed = TRUE)
})

Sys.setenv(YNOW_FNI_ROBOTS_FIXTURE = fix_deny)
denied_fetch <- ynow_us_earnings_call_fetch("MSFT")
check("robots block keeps the 8-K and records the IR gate", {
  sec_body <- denied_fetch$transcript_text %||% ""
  if (!nzchar(sec_body)) sec_body <- denied_fetch$excerpt %||% ""
  identical(denied_fetch$source_id, "sec_8k") &&
    identical(denied_fetch$ir_failure_mode, "robots_or_tos_block") &&
    isTRUE(denied_fetch$human_outbound) &&
    grepl("CapEx", sec_body, fixed = TRUE) &&
    live_hits == 0L
})
Sys.unsetenv("YNOW_FNI_HTML_FIXTURE")
Sys.unsetenv("YNOW_FNI_ROBOTS_FIXTURE")
rm(cached_fetch_sec_report_notes)

.ynow_fni_host_rate_mark("doc.twse.com.tw")
ynow_fni_register_known_url(
  "2330", "https://doc.twse.com.tw/nas/STR/233020261104M001.pdf", "mops_str_direct"
)
limited <- ynow_fni_mops_str_direct_fetch("2330")
check("per-host interval blocks a live document fetch", {
  identical(limited$failure_mode, "rate_limited") && live_hits == 0L
})
ynow_fni_rate_reset()
ynow_fni_known_urls_reset()

auth_url <- "https://ir-fixture.example:443@evil.example/static/transcripts/q.html"
auth_hit <- ynow_fni_ir_pdf_html_fetch(
  "MSFT", url = auth_url, html = html_body, robots_txt = robots_allow
)
dot_hit <- ynow_fni_mops_str_direct_fetch(
  "2330",
  url = "https://doc.twse.com.tw/nas/STR/../secret.pdf",
  pdf_text = mops_text,
  robots_txt = robots_allow
)
enc_hit <- ynow_fni_mops_str_direct_fetch(
  "2330",
  url = "https://doc.twse.com.tw/nas/STR/%2e%2e/secret.pdf",
  pdf_text = mops_text,
  robots_txt = robots_allow
)
check("userinfo and dot-segments never match the allow-list", {
  live_hits == 0L &&
    isFALSE(auth_hit$fetched_document) && identical(auth_hit$failure_mode, "robots_or_tos_block") &&
    isFALSE(dot_hit$fetched_document) && identical(dot_hit$failure_mode, "robots_or_tos_block") &&
    isFALSE(enc_hit$fetched_document) && identical(enc_hit$failure_mode, "robots_or_tos_block")
})
port_ok <- ynow_fni_mops_str_direct_fetch(
  "2330",
  url = "https://doc.twse.com.tw:443/nas/STR/233020261104M001.pdf",
  pdf_text = mops_text,
  robots_txt = robots_allow
)
check("port 443 is canonicalized onto the allow-listed host", {
  isTRUE(port_ok$ok) &&
    identical(port_ok$url, "https://doc.twse.com.tw/nas/STR/233020261104M001.pdf")
})
trick_robots <- paste(
  "User-agent: *",
  "Disallow: /static/transcripts/",
  "",
  "User-agent: app",
  "Allow: /",
  "",
  "User-agent: research",
  "Allow: /",
  "",
  "User-agent: aware",
  "Allow: /",
  sep = "\n"
)
trick <- ynow_fni_ir_pdf_html_fetch(
  "MSFT",
  url = "https://ir-fixture.example/static/transcripts/q.html",
  html = html_body,
  robots_txt = trick_robots
)
check("short robots tokens do not override User-agent: *", {
  isFALSE(trick$ok) && identical(trick$failure_mode, "robots_or_tos_block") &&
    identical(trick$fetched_document, FALSE)
})

live_calls <- character(0)
options(ynow.fni.http_get = function(url) {
  live_calls <<- c(live_calls, url)
  if (grepl("/robots.txt", url, fixed = TRUE)) {
    return(list(status = 200L, body = "User-agent: *\nAllow: /static/transcripts/\n", error = ""))
  }
  list(
    status = 200L,
    body = "<p>CEO: Question-and-Answer Session. Backlog of $1.2 billion.</p>",
    error = ""
  )
})
ynow_fni_rate_reset()
same <- ynow_fni_ir_pdf_html_fetch(
  "MSFT", url = "https://ir-fixture.example/static/transcripts/live.html"
)
again <- ynow_fni_ir_pdf_html_fetch(
  "MSFT", url = "https://ir-fixture.example/static/transcripts/live.html"
)
options(ynow.fni.http_get = function(url) {
  live_hits <<- live_hits + 1L
  stop(paste("live http not allowed in this test:", url))
})
check("one call may fetch robots and the document", {
  isTRUE(same$ok) &&
    grepl("Question-and-Answer Session", same$transcript_text %||% "", fixed = TRUE) &&
    length(live_calls) == 2L &&
    all(startsWith(live_calls, "https://ir-fixture.example/"))
})
check("the next call inside the interval does not request again", {
  identical(again$failure_mode, "rate_limited") && length(live_calls) == 2L
})

Sys.setenv(
  YNOW_SA_SCRAPE = "1",
  YNOW_SA_SCRAPE_FIXTURE_HTML = file.path(app_dir, "tests/fixtures/sa_transcript_sample.html"),
  YNOW_FNI_PDF_TEXT_FIXTURE = fix_mops,
  YNOW_FNI_ROBOTS_FIXTURE = fix_allow
)
ynow_fni_register_known_url(
  "8916", "https://doc.twse.com.tw/nas/STR/891620261104M001.pdf", "mops_str_direct"
)
tw_hit <- ynow_tw_earnings_call_fetch("8916.TW")
check("known STR URL beats Seeking Alpha last-resort", {
  identical(tw_hit$source_id, "mops_str_direct") &&
    grepl("問答", tw_hit$transcript_text %||% "", fixed = TRUE) &&
    grepl("google.com/search", tw_hit$ir_url %||% "", fixed = TRUE)
})
ynow_fni_known_urls_reset()
tw_sa <- ynow_tw_earnings_call_fetch("8916.TW")
check("without a known STR URL, SA last-resort still runs", {
  identical(tw_sa$source_id, "seeking_alpha_html")
})
Sys.unsetenv("YNOW_SA_SCRAPE_FIXTURE_HTML")
Sys.unsetenv("YNOW_FNI_PDF_TEXT_FIXTURE")
Sys.unsetenv("YNOW_FNI_ROBOTS_FIXTURE")
Sys.setenv(YNOW_SA_SCRAPE = "0")

tw_block_url <- "https://not-twse.example/nas/STR/2330.pdf"
ynow_fni_register_known_url("2330", tw_block_url, "mops_str_direct")
tw_empty <- ynow_tw_earnings_call_fetch("2330")
check("blocked STR leaves TW fetch on human outbound", {
  isFALSE(tw_empty$ok) &&
    identical(tw_empty$failure_mode, "robots_or_tos_block") &&
    isTRUE(tw_empty$human_outbound) &&
    grepl("google.com/search", tw_empty$ir_url %||% "", fixed = TRUE) &&
    live_hits == 0L
})

skipped <- ynow_fni_pdf_text_layer(charToRaw("%PDF-1.4 skip"))
check("SKIP_PY does not OCR and does not claim image-only", {
  identical(skipped$failure_mode, "parse_empty") &&
    identical(skipped$detail, "pdf_text_layer_extractor_unavailable") &&
    !nzchar(skipped$text)
})
py_bin <- file.path(app_dir, ".ynow_venv", "bin", "python")
if (file.exists(py_bin)) {
  pdf_tmp <- tempfile(fileext = ".pdf")
  py_tmp <- tempfile(fileext = ".py")
  writeLines(c(
    "content = b'BT /F1 12 Tf 36 100 Td (Question-and-Answer Session backlog) Tj ET\\n'",
    "objects = []",
    "objects.append(b'<< /Type /Catalog /Pages 2 0 R >>')",
    "objects.append(b'<< /Type /Pages /Kids [3 0 R] /Count 1 >>')",
    "objects.append(b'<< /Type /Page /Parent 2 0 R /MediaBox [0 0 300 144] /Contents 4 0 R /Resources << /Font << /F1 5 0 R >> >> >>')",
    "objects.append(b'<< /Length %d >>\\nstream\\n' % len(content) + content + b'endstream')",
    "objects.append(b'<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>')",
    "out = bytearray(b'%PDF-1.4\\n')",
    "offsets = [0]",
    "for i, obj in enumerate(objects, 1):",
    "    offsets.append(len(out))",
    "    out += ('%d 0 obj\\n' % i).encode() + obj + b'\\nendobj\\n'",
    "xref = len(out)",
    "out += ('xref\\n0 %d\\n' % (len(objects) + 1)).encode()",
    "out += b'0000000000 65535 f \\n'",
    "for off in offsets[1:]:",
    "    out += ('%010d 00000 n \\n' % off).encode()",
    "out += ('trailer << /Size %d /Root 1 0 R >>\\nstartxref\\n%d\\n%%%%EOF\\n' % (len(objects) + 1, xref)).encode()",
    sprintf("open(%s, 'wb').write(out)", deparse(pdf_tmp))
  ), py_tmp)
  status <- system2(py_bin, py_tmp, stdout = FALSE, stderr = FALSE)
  pdf_bytes <- if (file.exists(pdf_tmp)) readBin(pdf_tmp, raw(), n = 1e6) else raw(0)
  unlink(c(pdf_tmp, py_tmp))
  Sys.setenv(YNOW_DEBUG_SKIP_PY = "0")
  layer <- ynow_fni_pdf_text_layer(pdf_bytes)
  Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
  check("pypdf text layer keeps the PDF sentence", {
    identical(as.integer(status)[1], 0L) && identical(layer$failure_mode, "") &&
      grepl("Question-and-Answer Session", layer$text %||% "", fixed = TRUE)
  })
}

message(sprintf("\nPassed %d, Failed %d", ok, bad))
if (bad > 0L) quit(status = 1L)
