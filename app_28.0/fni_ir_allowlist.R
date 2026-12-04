# ==========================================
# FNI IR / MOPS STR allow-list (P5)
# ==========================================
# Optional fuller 法說 / earnings-call bodies for hosts that are explicitly
# allow-listed. This is not a generic IR crawler: unknown hosts never get a
# robots or document request. Blocked URLs stay human-outbound.
# Licensed API remains rank 1 on the US plan (see earnings_call_transcript_ingest.R).
# PDF policy: text layer only. Empty text layer → failure_mode pdf_image_only.
# No OCR and no LLM.

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

.YNOW_FNI_IR_UA <- "theYNowApp-research/28 (FNI allow-list; robots-aware)"
.YNOW_FNI_HOST_INTERVAL_SEC <- 1

# Exact host + path prefix. No subdomain wildcards.
# US company IR stays off this table until a host is reviewed and registered
# in-process for a test, or added here in a reviewed change.
.ynow_fni_static_allowlist <- function() {
  data.frame(
    host = c("doc.twse.com.tw", "mopsov.twse.com.tw"),
    path_prefix = c("/nas/STR/", "/nas/STR/"),
    market = c("TW", "TW"),
    source_id = c("mops_str_direct", "mops_str_direct"),
    tos_class = c("official_public", "official_public"),
    robots_policy = c("check_fail_closed", "check_fail_closed"),
    stringsAsFactors = FALSE
  )
}

.ynow_fni_allow_env <- new.env(parent = emptyenv())
.ynow_fni_allow_env$extra <- .ynow_fni_static_allowlist()[0, , drop = FALSE]
.ynow_fni_known_env <- new.env(parent = emptyenv())
.ynow_fni_rate_env <- new.env(parent = emptyenv())

.ynow_fni_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (length(v) != 1L || !nzchar(v) || is.na(v)) default else v
}

#' PDF text-layer policy (no OCR).
ynow_fni_pdf_text_layer_policy <- function() {
  list(
    policy = "text_layer_only",
    ocr = "forbidden",
    on_empty = "pdf_image_only",
    llm = "forbidden"
  )
}

ynow_fni_allowlist_reset <- function() {
  .ynow_fni_allow_env$extra <- .ynow_fni_static_allowlist()[0, , drop = FALSE]
  invisible(ynow_fni_allowlist_table())
}

ynow_fni_known_urls_reset <- function() {
  rm(list = ls(envir = .ynow_fni_known_env), envir = .ynow_fni_known_env)
  invisible(TRUE)
}

ynow_fni_rate_reset <- function() {
  rm(list = ls(envir = .ynow_fni_rate_env), envir = .ynow_fni_rate_env)
  invisible(TRUE)
}

#' Reviewed host registration. Does not accept wildcard hosts.
ynow_fni_allowlist_register <- function(host,
                                        path_prefix,
                                        market = c("US", "TW"),
                                        source_id = c("ir_pdf_html", "mops_str_direct"),
                                        tos_class = c("robots_allow", "official_public"),
                                        robots_policy = "check_fail_closed") {
  market <- match.arg(market)
  source_id <- match.arg(source_id)
  tos_class <- match.arg(tos_class)
  host <- tolower(trimws(.ynow_fni_chr(host)))
  path_prefix <- .ynow_fni_chr(path_prefix, "/")
  if (!nzchar(host) || grepl("[*]", host) || !grepl("^[a-z0-9.-]+$", host)) {
    stop("allow-list host must be an exact hostname")
  }
  if (!startsWith(path_prefix, "/")) path_prefix <- paste0("/", path_prefix)
  row <- data.frame(
    host = host,
    path_prefix = path_prefix,
    market = market,
    source_id = source_id,
    tos_class = tos_class,
    robots_policy = .ynow_fni_chr(robots_policy, "check_fail_closed"),
    stringsAsFactors = FALSE
  )
  extra <- .ynow_fni_allow_env$extra
  keep <- !(extra$host == host & extra$path_prefix == path_prefix & extra$source_id == source_id)
  .ynow_fni_allow_env$extra <- rbind(extra[keep, , drop = FALSE], row)
  invisible(row)
}

ynow_fni_allowlist_table <- function() {
  base <- .ynow_fni_static_allowlist()
  extra <- .ynow_fni_allow_env$extra
  if (!is.data.frame(extra) || !nrow(extra)) return(base)
  rbind(base, extra)
}

.ynow_fni_ticker_key <- function(ticker) {
  tk <- toupper(trimws(.ynow_fni_chr(ticker)))
  sub("\\.(TW|TWO|US)$", "", tk, ignore.case = TRUE)
}

ynow_fni_register_known_url <- function(ticker, url, source_id) {
  tk <- .ynow_fni_ticker_key(ticker)
  src <- .ynow_fni_chr(source_id)
  u <- trimws(.ynow_fni_chr(url))
  if (!nzchar(tk) || !nzchar(src) || !nzchar(u)) return(invisible(character(0)))
  key <- paste(tk, src, sep = "|")
  prev <- .ynow_fni_known_env[[key]]
  if (is.null(prev)) prev <- character(0)
  .ynow_fni_known_env[[key]] <- unique(c(prev, u))
  invisible(.ynow_fni_known_env[[key]])
}

.ynow_fni_env_pair <- function(ticker_var, url_var, ticker) {
  want <- .ynow_fni_ticker_key(Sys.getenv(ticker_var, unset = ""))
  url <- trimws(Sys.getenv(url_var, unset = ""))
  if (!nzchar(want) || !nzchar(url)) return(character(0))
  if (!identical(want, .ynow_fni_ticker_key(ticker))) return(character(0))
  url
}

ynow_fni_known_urls_for <- function(ticker, source_id) {
  tk <- .ynow_fni_ticker_key(ticker)
  src <- .ynow_fni_chr(source_id)
  key <- paste(tk, src, sep = "|")
  urls <- .ynow_fni_known_env[[key]]
  if (is.null(urls)) urls <- character(0)
  if (identical(src, "ir_pdf_html")) {
    urls <- c(urls, .ynow_fni_env_pair("YNOW_FNI_IR_TICKER", "YNOW_FNI_IR_URL", ticker))
  } else if (identical(src, "mops_str_direct")) {
    urls <- c(urls, .ynow_fni_env_pair("YNOW_FNI_MOPS_STR_TICKER", "YNOW_FNI_MOPS_STR_URL", ticker))
  }
  unique(urls[nzchar(urls)])
}

.ynow_fni_fetch_enabled <- function() {
  flag <- tolower(trimws(Sys.getenv("YNOW_FNI_IR_FETCH", unset = "1")))
  !flag %in% c("0", "false", "no", "off")
}

.ynow_fni_pct_decode <- function(x) {
  x <- .ynow_fni_chr(x)
  if (!nzchar(x) || !grepl("%", x, fixed = TRUE)) return(x)
  tryCatch(utils::URLdecode(x), error = function(e) "")
}

#' Collapse "." / ".." and percent-encoded segments. NULL if the path escapes root.
.ynow_fni_normalize_path <- function(path) {
  path <- .ynow_fni_pct_decode(path)
  if (!nzchar(path) || grepl("[\\\\?#@\\r\\n\\t]", path, perl = TRUE)) return(NULL)
  if (grepl("%", path, fixed = TRUE)) return(NULL)
  segs <- strsplit(path, "/", fixed = TRUE)[[1]]
  out <- character(0)
  for (s in segs) {
    if (!nzchar(s) || identical(s, ".")) next
    if (identical(s, "..")) {
      if (!length(out)) return(NULL)
      out <- out[-length(out)]
      next
    }
    out <- c(out, s)
  }
  paste0("/", paste(out, collapse = "/"))
}

#' Canonical https URL the client will request. Rejects userinfo, non-443 ports,
#' and paths that leave the allow-list prefix after dot-segment resolution.
.ynow_fni_parse_url <- function(url) {
  u <- trimws(.ynow_fni_chr(url))
  if (!grepl("^https://", u, ignore.case = TRUE)) return(NULL)
  if (grepl("[\\s\\\\]", u, perl = TRUE)) return(NULL)
  rest <- sub("^https://", "", u, ignore.case = TRUE)
  if (grepl("@", rest, fixed = TRUE)) return(NULL)
  hostport <- sub("[/?#].*", "", rest)
  pathq <- sub("^[^/?#]*", "", rest)
  pathq <- sub("#.*$", "", pathq)
  query <- ""
  if (grepl("?", pathq, fixed = TRUE)) {
    query <- sub("^[^?]*\\?", "", pathq)
    pathq <- sub("\\?.*$", "", pathq)
  }
  if (grepl(":", hostport, fixed = TRUE)) {
    port <- sub("^.*:", "", hostport)
    host <- tolower(sub(":.*$", "", hostport))
    if (!identical(port, "443")) return(NULL)
  } else {
    host <- tolower(hostport)
  }
  if (!nzchar(host) || !grepl("^[a-z0-9.-]+$", host)) return(NULL)
  if (grepl("^\\.|\\.\\.|\\.$", host)) return(NULL)
  path <- .ynow_fni_normalize_path(if (!nzchar(pathq)) "/" else pathq)
  if (is.null(path)) return(NULL)
  if (nzchar(query)) {
    query <- .ynow_fni_pct_decode(query)
    if (!nzchar(query) || grepl("[\\r\\n\\\\@]", query, perl = TRUE) || grepl("://", query, fixed = TRUE)) {
      return(NULL)
    }
  }
  canon <- paste0("https://", host, path)
  if (nzchar(query)) canon <- paste0(canon, "?", query)
  list(url = canon, host = host, path = path)
}

.ynow_fni_rewrite_official_url <- function(url) {
  u <- .ynow_fni_chr(url)
  u <- sub("^http://", "https://", u, ignore.case = TRUE)
  u <- sub(
    "^https://mopsov\\.twse\\.com\\.tw",
    "https://doc.twse.com.tw",
    u,
    ignore.case = TRUE
  )
  u
}

.ynow_fni_match_allow_row <- function(parts, source_id) {
  if (is.null(parts)) return(NULL)
  tab <- ynow_fni_allowlist_table()
  if (!nrow(tab)) return(NULL)
  for (i in seq_len(nrow(tab))) {
    if (!identical(tab$source_id[[i]], source_id)) next
    if (!identical(tab$host[[i]], parts$host)) next
    if (!startsWith(parts$path, tab$path_prefix[[i]])) next
    if (!tab$tos_class[[i]] %in% c("robots_allow", "official_public")) next
    return(as.list(tab[i, , drop = FALSE]))
  }
  NULL
}

ynow_fni_offline_gate <- function(ticker, source_id) {
  src <- .ynow_fni_chr(source_id)
  if (!src %in% c("ir_pdf_html", "mops_str_direct")) {
    return(list(enabled = FALSE, gate = "not_allowlist_slot"))
  }
  if (!isTRUE(.ynow_fni_fetch_enabled())) {
    return(list(enabled = FALSE, gate = "ir_fetch_off"))
  }
  urls <- ynow_fni_known_urls_for(ticker, src)
  if (!length(urls)) return(list(enabled = FALSE, gate = "known_url_missing"))
  for (u in urls) {
    parts <- .ynow_fni_parse_url(.ynow_fni_rewrite_official_url(u))
    if (!is.null(.ynow_fni_match_allow_row(parts, src))) {
      return(list(enabled = TRUE, gate = "allowlisted_pending_robots"))
    }
  }
  list(enabled = FALSE, gate = "robots_or_tos_block")
}

.ynow_fni_parse_robots <- function(txt) {
  lines <- strsplit(.ynow_fni_chr(txt), "\n", fixed = TRUE)[[1]]
  groups <- list()
  agents <- character(0)
  rules <- list()
  flush <- function() {
    if (length(agents)) {
      groups[[length(groups) + 1L]] <<- list(agents = agents, rules = rules)
    }
    agents <<- character(0)
    rules <<- list()
  }
  for (line in lines) {
    line <- sub("#.*$", "", line)
    line <- trimws(line)
    if (!nzchar(line)) {
      flush()
      next
    }
    parts <- strsplit(line, ":", fixed = TRUE)[[1]]
    if (length(parts) < 2L) next
    key <- tolower(trimws(parts[[1]]))
    val <- trimws(paste(parts[-1], collapse = ":"))
    if (identical(key, "user-agent")) {
      if (length(rules)) flush()
      agents <- c(agents, val)
    } else if (key %in% c("allow", "disallow")) {
      rules[[length(rules) + 1L]] <- list(kind = key, path = val)
    }
  }
  flush()
  groups
}

#' TRUE when robots.txt allows path for our research UA. No matching group → deny.
ynow_fni_robots_allows <- function(robots_txt, path, ua = .YNOW_FNI_IR_UA) {
  groups <- .ynow_fni_parse_robots(robots_txt)
  if (!length(groups)) {
    return(list(allow = FALSE, detail = "robots_empty_or_unparsed"))
  }
  ua_l <- tolower(.ynow_fni_chr(ua))
  # Product token only. A robots token must be a prefix of that token
  # (length >= 8), not a substring of the comment in the UA.
  product <- sub("[/ ].*$", "", ua_l)
  specific <- NULL
  specific_n <- 0L
  star <- NULL
  for (g in groups) {
    agents <- tolower(g$agents)
    if (any(agents == "*")) star <- g
    for (a in agents) {
      if (!nzchar(a) || identical(a, "*")) next
      if (nchar(a) >= 8L && startsWith(product, a) && nchar(a) > specific_n) {
        specific <- g
        specific_n <- nchar(a)
      }
    }
  }
  g <- if (!is.null(specific)) specific else star
  if (is.null(g)) return(list(allow = FALSE, detail = "robots_no_matching_agent"))
  path <- .ynow_fni_chr(path, "/")
  best_len <- -1L
  best_allow <- TRUE
  matched <- FALSE
  for (rule in g$rules) {
    rp <- .ynow_fni_chr(rule$path)
    if (!nzchar(rp)) {
      if (identical(rule$kind, "disallow") && !matched) {
        best_allow <- TRUE
        best_len <- 0L
      }
      next
    }
    if (startsWith(path, rp)) {
      matched <- TRUE
      len <- nchar(rp)
      allow <- identical(rule$kind, "allow")
      if (len > best_len || (len == best_len && allow)) {
        best_len <- len
        best_allow <- allow
      }
    }
  }
  if (!matched && best_len < 0L) best_allow <- TRUE
  list(allow = isTRUE(best_allow), detail = if (isTRUE(best_allow)) "robots_allow" else "robots_disallow")
}

.ynow_fni_strip_html <- function(html) {
  h <- .ynow_fni_chr(html)
  if (!nzchar(h)) return("")
  h <- gsub("(?is)<script[^>]*>.*?</script>", " ", h, perl = TRUE)
  h <- gsub("(?is)<style[^>]*>.*?</style>", " ", h, perl = TRUE)
  h <- gsub("<[^>]+>", "\n", h, perl = TRUE)
  h <- gsub("&nbsp;", " ", h, fixed = TRUE)
  h <- gsub("&amp;", "&", h, fixed = TRUE)
  h <- gsub("&lt;", "<", h, fixed = TRUE)
  h <- gsub("&gt;", ">", h, fixed = TRUE)
  h <- gsub("&#39;", "'", h, fixed = TRUE)
  h <- gsub("&quot;", "\"", h, fixed = TRUE)
  lines <- strsplit(h, "\n", fixed = TRUE)[[1]]
  lines <- trimws(lines)
  paste(lines[nzchar(lines)], collapse = "\n")
}

.ynow_fni_read_fixture <- function(path) {
  p <- trimws(.ynow_fni_chr(path))
  if (!nzchar(p) || !file.exists(p)) return(NULL)
  paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.ynow_fni_host_rate_limited <- function(host) {
  host <- tolower(.ynow_fni_chr(host))
  if (!nzchar(host)) return(FALSE)
  prev <- .ynow_fni_rate_env[[host]]
  if (is.null(prev)) return(FALSE)
  (as.numeric(Sys.time()) - as.numeric(prev)) < .YNOW_FNI_HOST_INTERVAL_SEC
}

.ynow_fni_host_rate_mark <- function(host) {
  host <- tolower(.ynow_fni_chr(host))
  if (nzchar(host)) .ynow_fni_rate_env[[host]] <- Sys.time()
  invisible(TRUE)
}

.ynow_fni_python_bin <- function() {
  env <- trimws(Sys.getenv("YNOW_PYTHON", unset = ""))
  if (nzchar(env) && file.exists(env)) return(env)
  cands <- c(
    file.path(getwd(), ".ynow_venv", "bin", "python"),
    file.path(getwd(), "app_28.0", ".ynow_venv", "bin", "python")
  )
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[[1]] else ""
}

.ynow_fni_skip_py <- function() {
  flag <- tolower(trimws(Sys.getenv("YNOW_DEBUG_SKIP_PY", unset = "0")))
  flag %in% c("1", "true", "yes", "on")
}

#' Text-layer extract only. Empty layer → pdf_image_only. Missing extractor → parse_empty.
ynow_fni_pdf_text_layer <- function(pdf_bytes) {
  if (!is.raw(pdf_bytes) || length(pdf_bytes) < 5L) {
    return(list(text = "", failure_mode = "parse_empty", detail = "pdf_bytes_missing"))
  }
  if (isTRUE(.ynow_fni_skip_py())) {
    return(list(
      text = "", failure_mode = "parse_empty",
      detail = "pdf_text_layer_extractor_unavailable"
    ))
  }
  py <- .ynow_fni_python_bin()
  if (!nzchar(py)) {
    return(list(
      text = "", failure_mode = "parse_empty",
      detail = "pdf_text_layer_extractor_unavailable"
    ))
  }
  pdf_path <- tempfile(fileext = ".pdf")
  py_path <- tempfile(fileext = ".py")
  on.exit(unlink(c(pdf_path, py_path)), add = TRUE)
  writeBin(pdf_bytes, pdf_path)
  writeLines(c(
    "import sys",
    "from pypdf import PdfReader",
    "reader = PdfReader(sys.argv[1])",
    "parts = []",
    "for i, page in enumerate(reader.pages):",
    "    if i >= 40:",
    "        break",
    "    try:",
    "        t = page.extract_text() or ''",
    "    except Exception:",
    "        t = ''",
    "    if t:",
    "        parts.append(t)",
    "sys.stdout.write('\\n'.join(parts))"
  ), py_path, useBytes = FALSE)
  out <- tryCatch(
    system2(py, c(py_path, pdf_path), stdout = TRUE, stderr = FALSE),
    error = function(e) NULL
  )
  status <- attr(out, "status")
  if (is.null(out) || (!is.null(status) && !identical(as.integer(status)[1], 0L))) {
    return(list(text = "", failure_mode = "parse_empty", detail = "pdf_text_layer_extractor_failed"))
  }
  text <- paste(out, collapse = "\n")
  if (!nzchar(trimws(text))) {
    return(list(text = "", failure_mode = "pdf_image_only", detail = "no text layer; OCR is not used"))
  }
  list(text = text, failure_mode = "", detail = "text_layer")
}

.ynow_fni_http_get_raw <- function(url) {
  hook <- getOption("ynow.fni.http_get_raw", NULL)
  if (is.function(hook)) return(hook(url))
  hook_text <- getOption("ynow.fni.http_get", NULL)
  if (is.function(hook_text)) return(hook_text(url))
  if (!requireNamespace("httr", quietly = TRUE)) {
    return(list(status = 0L, raw = raw(0), error = "httr_missing"))
  }
  resp <- tryCatch(
    httr::GET(
      url,
      httr::timeout(20),
      httr::config(followlocation = 0L),
      httr::add_headers(`User-Agent` = .YNOW_FNI_IR_UA, Accept = "application/pdf,*/*;q=0.8")
    ),
    error = function(e) e
  )
  if (inherits(resp, "error")) {
    return(list(status = 0L, raw = raw(0), error = "http_error"))
  }
  list(
    status = as.integer(httr::status_code(resp))[1],
    raw = httr::content(resp, as = "raw"),
    error = ""
  )
}

.ynow_fni_http_get <- function(url) {
  hook <- getOption("ynow.fni.http_get", NULL)
  if (is.function(hook)) return(hook(url))
  if (!requireNamespace("httr", quietly = TRUE)) {
    return(list(status = 0L, body = "", error = "httr_missing"))
  }
  resp <- tryCatch(
    httr::GET(
      url,
      httr::timeout(12),
      httr::config(followlocation = 0L),
      httr::add_headers(`User-Agent` = .YNOW_FNI_IR_UA, Accept = "text/html,application/pdf;q=0.9,*/*;q=0.8")
    ),
    error = function(e) e
  )
  if (inherits(resp, "error")) {
    return(list(status = 0L, body = "", error = "http_error"))
  }
  status <- httr::status_code(resp)
  body <- tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"), error = function(e) "")
  list(status = as.integer(status)[1], body = .ynow_fni_chr(body), error = "")
}

.ynow_fni_blocked <- function(ticker, source_id, url, failure_mode, gate, detail = "", tos_class = "human_outbound") {
  list(
    ok = FALSE,
    status = "empty",
    ticker = .ynow_fni_ticker_key(ticker),
    source_id = source_id,
    credibility = if (identical(source_id, "mops_str_direct")) "estimate" else "management",
    automation = "human_outbound",
    human_outbound = TRUE,
    tos_class = tos_class,
    title = "",
    url = "",
    outbound_url = .ynow_fni_chr(url),
    published = "",
    transcript_text = "",
    excerpt = "",
    failure_mode = failure_mode,
    empty_reason = failure_mode,
    fetched_document = FALSE,
    gates = list(list(gate = gate, pass = FALSE, detail = .ynow_fni_chr(detail), failure_mode = failure_mode))
  )
}

.ynow_fni_status_failure <- function(status) {
  status <- suppressWarnings(as.integer(status)[1])
  if (!is.finite(status) || status == 0L) return("http_5xx")
  if (status == 429L) return("rate_limited")
  if (status >= 300L && status < 400L) return("robots_or_tos_block")
  if (status >= 500L) return("http_5xx")
  if (status >= 400L) return("http_4xx")
  ""
}

#' Gate + optional fixture/live fetch for one known allow-listed URL.
ynow_fni_fetch_gated <- function(ticker,
                                 url,
                                 source_id = c("ir_pdf_html", "mops_str_direct"),
                                 robots_txt = NULL,
                                 html = NULL,
                                 pdf_text = NULL,
                                 http_status = NULL) {
  source_id <- match.arg(source_id)
  raw_url <- trimws(.ynow_fni_chr(url))
  if (!isTRUE(.ynow_fni_fetch_enabled())) {
    return(.ynow_fni_blocked(ticker, source_id, raw_url, "ir_fetch_off", "ir_fetch_off", "YNOW_FNI_IR_FETCH"))
  }
  if (!nzchar(raw_url)) {
    return(.ynow_fni_blocked(ticker, source_id, "", "known_url_missing", "known_url_missing"))
  }
  rewritten <- .ynow_fni_rewrite_official_url(raw_url)
  parts <- .ynow_fni_parse_url(rewritten)
  if (is.null(parts)) {
    return(.ynow_fni_blocked(
      ticker, source_id, raw_url, "robots_or_tos_block", "https_required",
      "only https allow-listed URLs are fetched"
    ))
  }
  row <- .ynow_fni_match_allow_row(parts, source_id)
  if (is.null(row)) {
    return(.ynow_fni_blocked(
      ticker, source_id, rewritten, "robots_or_tos_block", "host_allowlist",
      "host or path is not on the allow-list"
    ))
  }

  robots_body <- robots_txt
  if (is.null(robots_body)) {
    robots_body <- .ynow_fni_read_fixture(Sys.getenv("YNOW_FNI_ROBOTS_FIXTURE", unset = ""))
  }
  fixture_body <- !is.null(html) || !is.null(pdf_text) || !is.null(http_status) ||
    nzchar(Sys.getenv("YNOW_FNI_HTML_FIXTURE", unset = "")) ||
    nzchar(Sys.getenv("YNOW_FNI_PDF_TEXT_FIXTURE", unset = ""))

  robots_gate <- NULL
  # One interval covers robots.txt and the document in this call.
  # A later call inside the window is rate_limited before any request.
  live_slot <- FALSE
  if (is.null(robots_body)) {
    if (fixture_body && identical(row$tos_class, "official_public")) {
      robots_gate <- list(allow = TRUE, detail = "fixture_official_robots_unspecified")
    } else if (fixture_body) {
      return(.ynow_fni_blocked(
        ticker, source_id, parts$url, "robots_or_tos_block", "robots",
        "robots_txt_required", tos_class = "human_outbound"
      ))
    } else if (isTRUE(.ynow_fni_host_rate_limited(parts$host))) {
      return(.ynow_fni_blocked(ticker, source_id, parts$url, "rate_limited", "rate_limited", parts$host))
    } else {
      live_slot <- TRUE
      .ynow_fni_host_rate_mark(parts$host)
      robots_url <- paste0("https://", parts$host, "/robots.txt")
      got <- .ynow_fni_http_get(robots_url)
      st <- .ynow_fni_status_failure(got$status)
      if (nzchar(st)) {
        if (identical(st, "http_4xx") && identical(got$status, 404L) &&
              identical(row$tos_class, "official_public")) {
          robots_gate <- list(allow = TRUE, detail = "robots_404_official_path_allow")
        } else {
          mode <- if (identical(st, "rate_limited")) "rate_limited" else "robots_or_tos_block"
          if (identical(st, "http_5xx")) mode <- "http_5xx"
          if (identical(st, "http_4xx")) mode <- "robots_or_tos_block"
          return(.ynow_fni_blocked(ticker, source_id, rewritten, mode, "robots", st))
        }
      } else {
        robots_gate <- ynow_fni_robots_allows(got$body, parts$path)
      }
    }
  } else {
    robots_gate <- ynow_fni_robots_allows(robots_body, parts$path)
  }
  if (!isTRUE(robots_gate$allow)) {
    return(.ynow_fni_blocked(
      ticker, source_id, rewritten, "robots_or_tos_block", "robots",
      robots_gate$detail
    ))
  }

  kind <- if (grepl("\\.pdf$", parts$path, ignore.case = TRUE)) "pdf" else "html"
  text <- ""
  doc_status <- 200L
  if (!is.null(http_status)) {
    doc_status <- suppressWarnings(as.integer(http_status)[1])
  }
  if (identical(kind, "pdf")) {
    if (!is.null(pdf_text)) {
      text <- .ynow_fni_chr(pdf_text)
    } else {
      text <- .ynow_fni_chr(.ynow_fni_read_fixture(Sys.getenv("YNOW_FNI_PDF_TEXT_FIXTURE", unset = "")))
    }
  } else if (!is.null(html)) {
    text <- .ynow_fni_strip_html(html)
  } else {
    html_fix <- .ynow_fni_read_fixture(Sys.getenv("YNOW_FNI_HTML_FIXTURE", unset = ""))
    if (!is.null(html_fix)) text <- .ynow_fni_strip_html(html_fix)
  }

  need_live_doc <- !nzchar(text) && is.null(html) && is.null(pdf_text) && is.null(http_status) &&
    !nzchar(Sys.getenv("YNOW_FNI_HTML_FIXTURE", unset = "")) &&
    !nzchar(Sys.getenv("YNOW_FNI_PDF_TEXT_FIXTURE", unset = ""))
  if (isTRUE(need_live_doc)) {
    if (!isTRUE(live_slot)) {
      if (isTRUE(.ynow_fni_host_rate_limited(parts$host))) {
        return(.ynow_fni_blocked(ticker, source_id, parts$url, "rate_limited", "rate_limited", parts$host))
      }
      .ynow_fni_host_rate_mark(parts$host)
    }
    if (identical(kind, "pdf")) {
      got <- .ynow_fni_http_get_raw(parts$url)
      doc_status <- got$status
      st <- .ynow_fni_status_failure(doc_status)
      if (nzchar(st)) {
        return(.ynow_fni_blocked(ticker, source_id, rewritten, st, "document_http", as.character(doc_status)))
      }
      layer <- ynow_fni_pdf_text_layer(got$raw %||% raw(0))
      if (nzchar(.ynow_fni_chr(layer$failure_mode))) {
        if (identical(layer$failure_mode, "pdf_image_only")) {
          return(.ynow_fni_finish_pdf_empty(ticker, source_id, parts, row, robots_gate))
        }
        out <- .ynow_fni_blocked(
          ticker, source_id, rewritten, "parse_empty", "pdf_text_layer", layer$detail
        )
        out$tos_class <- row$tos_class
        out$pdf_policy <- ynow_fni_pdf_text_layer_policy()
        out$gates <- list(
          list(gate = "host_allowlist", pass = TRUE, detail = parts$host),
          list(gate = "robots", pass = TRUE, detail = robots_gate$detail),
          list(gate = "pdf_text_layer", pass = FALSE, detail = layer$detail, failure_mode = "parse_empty")
        )
        return(out)
      }
      text <- layer$text
    } else {
      got <- .ynow_fni_http_get(parts$url)
      doc_status <- got$status
      st <- .ynow_fni_status_failure(doc_status)
      if (nzchar(st)) {
        return(.ynow_fni_blocked(ticker, source_id, rewritten, st, "document_http", as.character(doc_status)))
      }
      text <- .ynow_fni_strip_html(got$body)
    }
  } else {
    st <- .ynow_fni_status_failure(doc_status)
    if (!is.null(http_status) && nzchar(st)) {
      return(.ynow_fni_blocked(ticker, source_id, rewritten, st, "document_http", as.character(doc_status)))
    }
  }

  if (identical(kind, "pdf") && !nzchar(trimws(text))) {
    return(.ynow_fni_finish_pdf_empty(ticker, source_id, parts, row, robots_gate))
  }
  if (!nzchar(trimws(text))) {
    out <- .ynow_fni_blocked(ticker, source_id, rewritten, "parse_empty", "parse_empty", "body had no text")
    out$tos_class <- row$tos_class
    out$gates <- list(
      list(gate = "host_allowlist", pass = TRUE, detail = parts$host),
      list(gate = "robots", pass = TRUE, detail = robots_gate$detail),
      list(gate = "parse_empty", pass = FALSE, detail = "no text", failure_mode = "parse_empty")
    )
    return(out)
  }
  excerpt <- substr(gsub("\\s+", " ", text), 1L, 420L)
  out <- list(
    ok = TRUE,
    status = "ok",
    ticker = .ynow_fni_ticker_key(ticker),
    source_id = source_id,
    credibility = if (identical(source_id, "mops_str_direct")) "estimate" else "management",
    automation = if (identical(row$tos_class, "official_public")) "official_public" else "robots_allow",
    human_outbound = FALSE,
    tos_class = row$tos_class,
    title = paste(.ynow_fni_ticker_key(ticker), if (identical(source_id, "mops_str_direct")) "MOPS STR" else "IR"),
    url = parts$url,
    outbound_url = parts$url,
    published = .ynow_fni_published_from_str(parts$url),
    transcript_text = text,
    excerpt = excerpt,
    failure_mode = "",
    empty_reason = "",
    fetched_document = TRUE,
    pdf_policy = if (identical(kind, "pdf")) ynow_fni_pdf_text_layer_policy() else NULL,
    gates = list(
      list(gate = "host_allowlist", pass = TRUE, detail = parts$host),
      list(gate = "tos_class", pass = TRUE, detail = row$tos_class),
      list(gate = "robots", pass = TRUE, detail = robots_gate$detail)
    )
  )
  if (exists(".ynow_us_ec_extract_facts", mode = "function")) {
    facts <- tryCatch(.ynow_us_ec_extract_facts(text), error = function(e) NULL)
    if (is.list(facts)) {
      out$backlog <- facts$backlog
      out$bookings <- facts$bookings
      out$capex <- facts$capex
      out$themes <- facts$themes
      out$suppliers <- facts$suppliers %||% list()
      out$customers <- facts$customers %||% list()
      out$order_lines <- facts$order_lines %||% list()
      if (nzchar(.ynow_fni_chr(facts$excerpt))) out$excerpt <- facts$excerpt
    }
  }
  if (exists(".ynow_ec_finalize_with_keywords", mode = "function")) {
    out <- tryCatch(.ynow_ec_finalize_with_keywords(out, text = text), error = function(e) out)
  }
  out
}

.ynow_fni_finish_pdf_empty <- function(ticker, source_id, parts, row, robots_gate) {
  out <- .ynow_fni_blocked(
    ticker, source_id, parts$url, "pdf_image_only", "pdf_text_layer",
    "no text layer; OCR is not used"
  )
  out$tos_class <- row$tos_class
  out$url <- ""
  out$outbound_url <- parts$url
  out$human_outbound <- TRUE
  out$pdf_policy <- ynow_fni_pdf_text_layer_policy()
  out$gates <- list(
    list(gate = "host_allowlist", pass = TRUE, detail = parts$host),
    list(gate = "robots", pass = TRUE, detail = robots_gate$detail),
    list(gate = "pdf_text_layer", pass = FALSE, detail = "pdf_image_only", failure_mode = "pdf_image_only")
  )
  out
}

.ynow_fni_published_from_str <- function(url) {
  m <- regexec("/nas/STR/[0-9A-Za-z]+(20[0-9]{6})[MEme]", .ynow_fni_chr(url), perl = TRUE)
  hit <- regmatches(.ynow_fni_chr(url), m)[[1]]
  if (length(hit) < 2L) return("")
  ymd <- hit[[2]]
  paste0(substr(ymd, 1L, 4L), "-", substr(ymd, 5L, 6L), "-", substr(ymd, 7L, 8L))
}

.ynow_fni_fetch_first <- function(ticker, source_id, robots_txt = NULL, html = NULL,
                                  pdf_text = NULL, http_status = NULL, url = NULL) {
  urls <- if (!is.null(url) && nzchar(.ynow_fni_chr(url))) {
    .ynow_fni_chr(url)
  } else {
    ynow_fni_known_urls_for(ticker, source_id)
  }
  if (!length(urls)) {
    return(.ynow_fni_blocked(ticker, source_id, "", "known_url_missing", "known_url_missing"))
  }
  last <- NULL
  for (u in urls) {
    got <- ynow_fni_fetch_gated(
      ticker, u, source_id = source_id,
      robots_txt = robots_txt, html = html, pdf_text = pdf_text, http_status = http_status
    )
    last <- got
    if (is.list(got) && isTRUE(got$ok) && identical(got$status %||% "", "ok")) return(got)
  }
  last
}

ynow_fni_ir_pdf_html_fetch <- function(ticker, url = NULL, robots_txt = NULL, html = NULL,
                                       pdf_text = NULL, http_status = NULL) {
  .ynow_fni_fetch_first(
    ticker, "ir_pdf_html",
    robots_txt = robots_txt, html = html, pdf_text = pdf_text,
    http_status = http_status, url = url
  )
}

ynow_fni_mops_str_direct_fetch <- function(ticker, url = NULL, robots_txt = NULL, html = NULL,
                                           pdf_text = NULL, http_status = NULL) {
  .ynow_fni_fetch_first(
    ticker, "mops_str_direct",
    robots_txt = robots_txt, html = html, pdf_text = pdf_text,
    http_status = http_status, url = url
  )
}
