# ==========================================
# Stance lexicon accumulate → propose (no LLM)
# ==========================================
# Repeatable loop for the traditional FNI workflow. Does not collapse stages:
#   draw (seeded strata) → ingest preferred sources → normalize → segment
#   → durable JSONL → score candidates (frequency × source credibility)
# Absence of the original adjective seeds is not a dead end. Score the
# label-plus-number lines 法說／IR actually printed (年增率, YoY, QoQ,
# 營運展望 band, ppts, CAGR) on orders, customers, supply chain, and results.
# Polarity copies that disclosure. Do not add a separate score.
# Matrix output is not part of this store and stays UI-hidden in the pipeline.
#
# Live bodies: app_28.0/data/fni_stance_accumulate/*.jsonl (gitignored).
# Re-run: Rscript scripts/fni_stance_accumulate.R --seed 20261202 --n-per 2

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

.ynow_fni_acc_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

#' Strata used for the multi-random draw. One pool per market slice.
ynow_fni_stance_strata <- function() {
  list(
    us_tech = c("AAPL", "MSFT", "NVDA", "GOOGL", "AMZN", "META", "AVGO"),
    us_other = c("JPM", "JNJ", "XOM", "WMT", "KO", "CAT", "UNH", "PG"),
    tw_electronics = c("2330.TW", "2317.TW", "2454.TW", "2308.TW", "2303.TW", "3711.TW"),
    tw_other = c("2881.TW", "2882.TW", "1301.TW", "2412.TW", "1216.TW", "2912.TW", "2002.TW")
  )
}

#' Seeded draw without replacement inside each stratum.
#' Restores .Random.seed so a later valuation draw is not coupled to this pass.
ynow_fni_stance_draw_tickers <- function(seed = 20261202L, n_per = 2L) {
  seed <- suppressWarnings(as.integer(seed)[1])
  n_per <- suppressWarnings(as.integer(n_per)[1])
  if (!is.finite(seed)) seed <- 20261202L
  if (!is.finite(n_per) || n_per < 1L) n_per <- 1L
  strata <- ynow_fni_stance_strata()
  prev <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  on.exit({
    if (is.null(prev)) {
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    } else {
      assign(".Random.seed", prev, envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  unlist(lapply(strata, function(pool) {
    sample(pool, min(n_per, length(pool)))
  }), use.names = FALSE)
}

#' Source credibility → score weight. Filing and slide estimates still count;
#' last-resort HTML counts less. Unknown sources stay in the middle.
ynow_fni_stance_credibility_weight <- function(credibility) {
  switch(
    .ynow_fni_acc_chr(credibility),
    management = 1.0,
    filing = 0.70,
    estimate = 0.55,
    last_resort = 0.25,
    0.40
  )
}

#' Watch patterns the proposer counts but does not write into the lexicon.
#' `reject` rows are known false hits (8-K cover, cash-flow parenthesis, bare growth).
#' Other rows are situation-tied candidates for a later lexicon review.
ynow_fni_stance_watch_catalog <- function() {
  list(
    list(
      id = "watch_guidance_revision",
      situation = "guidance",
      pattern = paste0(
        "(?:上修|下修|調升|調降).{0,16}(?:財測|展望|指引|營收|毛利)",
        "|(?:財測|展望|指引).{0,16}(?:上修|下修|調升|調降)"
      )
    ),
    list(
      id = "watch_guidance_verb_en",
      situation = "guidance",
      pattern = "(?i)(?<![A-Za-z])(?:raised|lowered|raising|lowering)\\s+(?:guidance|outlook|revenue|margin)"
    ),
    list(
      id = "watch_orders_zh",
      situation = "orders",
      pattern = "(?:在手訂單|接單|訂單能見度).{0,16}(?:成長|下滑|持平|增溫|轉弱|加速)"
    ),
    list(
      id = "watch_supply_zh",
      situation = "supply_chain",
      pattern = "(?:供應鏈|供應商|上游).{0,16}(?:吃緊|舒緩|中斷|穩定供貨|供貨)"
    ),
    list(
      id = "reject_emerging_growth",
      situation = "reject",
      pattern = "(?i)emerging growth company"
    ),
    list(
      id = "reject_cash_delta",
      situation = "reject",
      pattern = "增加\\s*[（(]\\s*減少\\s*[）)]"
    ),
    list(
      id = "reject_bare_growth",
      situation = "reject",
      pattern = "(?i)(?<![A-Za-z])growth(?![A-Za-z])"
    )
  )
}

.ynow_fni_acc_quote <- function(text, start, end, pad = 48L) {
  txt <- as.character(text %||% "")[1]
  n <- nchar(txt)
  if (!nzchar(txt) || n < 1L) return("")
  a <- max(1L, as.integer(start) - as.integer(pad))
  b <- min(n, as.integer(end) + as.integer(pad))
  if (!is.finite(a) || !is.finite(b) || b < a) return("")
  q <- substr(txt, a, b)
  if (nchar(q) > 180L) q <- substr(q, 1L, 180L)
  q
}

.ynow_fni_acc_bump <- function(bucket, id, situation, polarity, weight, quote, channel = "") {
  key <- paste(id, polarity, sep = "\001")
  if (!exists(key, envir = bucket, inherits = FALSE)) {
    assign(key, list(
      id = id,
      situation = situation,
      polarity = polarity,
      channel = channel,
      n = 0L,
      score = 0,
      example = quote
    ), envir = bucket)
  }
  cur <- get(key, envir = bucket)
  cur$n <- cur$n + 1L
  cur$score <- cur$score + as.numeric(weight)
  if (!nzchar(cur$example) && nzchar(quote)) cur$example <- quote
  assign(key, cur, envir = bucket)
  invisible(TRUE)
}

#' Score accumulated paragraph records with the live stance matcher plus watch patterns.
#' `records` are document objects (type == "document") or a list of those.
ynow_fni_stance_score_records <- function(records, lexicon = NULL) {
  if (is.null(lexicon)) {
    if (!exists("ynow_fni_lexicon_load", mode = "function")) {
      stop("ynow_fni_lexicon_load is not loaded")
    }
    lexicon <- ynow_fni_lexicon_load()
  }
  docs <- Filter(function(r) {
    is.list(r) && (is.null(r$type) || identical(as.character(r$type %||% ""), "document"))
  }, records %||% list())
  lex_bucket <- new.env(parent = emptyenv())
  watch_bucket <- new.env(parent = emptyenv())
  n_docs <- 0L
  n_para <- 0L
  n_chars <- 0L
  watch <- ynow_fni_stance_watch_catalog()
  for (doc in docs) {
    if (!isTRUE(doc$ok %||% FALSE) && !length(doc$paragraphs %||% list())) next
    if (isTRUE(doc$ok %||% FALSE)) n_docs <- n_docs + 1L
    w <- ynow_fni_stance_credibility_weight(doc$credibility)
    n_chars <- n_chars + suppressWarnings(as.integer(doc$char_count %||% 0L)[1] %||% 0L)
    for (para in doc$paragraphs %||% list()) {
      text <- .ynow_fni_acc_chr(para$text)
      if (!nzchar(text)) next
      n_para <- n_para + 1L
      if (exists(".ynow_fni_as_match_stance", mode = "function")) {
        hits <- .ynow_fni_as_match_stance(text, lexicon$stance %||% list())
        for (hit in hits) {
          spans <- hit$spans %||% list(list(start = hit$char_start, end = hit$char_end))
          if (!length(spans)) spans <- list(list(start = hit$char_start, end = hit$char_end))
          for (sp in spans) {
            .ynow_fni_acc_bump(
              lex_bucket,
              id = .ynow_fni_acc_chr(hit$term),
              situation = .ynow_fni_acc_chr(hit$situation),
              polarity = .ynow_fni_acc_chr(hit$polarity, "neutral"),
              weight = w,
              quote = .ynow_fni_acc_quote(text, sp$start, sp$end),
              channel = .ynow_fni_acc_chr(hit$channel)
            )
          }
        }
      }
      for (wp in watch) {
        ms <- if (exists(".ynow_fni_as_regex_matches", mode = "function")) {
          Filter(Negate(is.null), .ynow_fni_as_regex_matches(text, wp$pattern))
        } else {
          list()
        }
        if (!length(ms)) next
        kept <- ms
        if (exists("ynow_fni_stance_span_is_false_hit", mode = "function") &&
            !identical(wp$situation, "reject")) {
          kept <- Filter(function(m) {
            !isTRUE(ynow_fni_stance_span_is_false_hit(text, m$start, m$end))
          }, ms)
        }
        if (!length(kept)) next
        m <- kept[[1]]
        .ynow_fni_acc_bump(
          watch_bucket,
          id = wp$id,
          situation = wp$situation,
          polarity = if (identical(wp$situation, "reject")) "reject" else "watch",
          weight = w,
          quote = .ynow_fni_acc_quote(text, m$start, m$end),
          channel = "watch"
        )
      }
    }
  }
  dump_bucket <- function(bucket) {
    keys <- ls(bucket)
    rows <- lapply(keys, function(k) get(k, envir = bucket, inherits = FALSE))
    rows <- rows[order(vapply(rows, function(r) -as.numeric(r$score), numeric(1)))]
    rows
  }
  list(
    lexicon_version = .ynow_fni_acc_chr(lexicon$version),
    documents = n_docs,
    paragraphs = n_para,
    chars = n_chars,
    lexicon_hits = dump_bucket(lex_bucket),
    watch_hits = dump_bucket(watch_bucket)
  )
}

#' Normalize + segment one ingest package into a durable document record.
ynow_fni_stance_accumulate_package <- function(pkg, seed = NA_integer_) {
  pkg <- pkg %||% list()
  txt <- .ynow_fni_acc_chr(pkg$transcript_text)
  paras <- list()
  if (nzchar(txt) && exists("ynow_fni_stage_normalize", mode = "function")) {
    norm <- tryCatch(ynow_fni_stage_normalize(txt), error = function(e) NULL)
    if (is.list(norm) && isTRUE(norm$ok) && exists("ynow_fni_stage_segment", mode = "function")) {
      seg <- tryCatch(ynow_fni_stage_segment(norm$normalized_text), error = function(e) NULL)
      paras <- lapply(seg$paragraphs %||% list(), function(p) {
        list(
          id = .ynow_fni_acc_chr(p$para_id),
          section = .ynow_fni_acc_chr(p$section_hint),
          text = .ynow_fni_acc_chr(p$text)
        )
      })
    }
  }
  list(
    type = "document",
    seed = suppressWarnings(as.integer(seed)[1]),
    ticker = .ynow_fni_acc_chr(pkg$ticker),
    market = .ynow_fni_acc_chr(pkg$market),
    source_id = .ynow_fni_acc_chr(pkg$source_id),
    credibility = .ynow_fni_acc_chr(pkg$credibility),
    url = .ynow_fni_acc_chr(pkg$url),
    published = .ynow_fni_acc_chr(pkg$published),
    title = .ynow_fni_acc_chr(pkg$title),
    ok = isTRUE(pkg$ok) && nzchar(txt),
    empty_reason = .ynow_fni_acc_chr(pkg$empty_reason),
    char_count = nchar(txt),
    paragraphs = paras
  )
}

ynow_fni_stance_append_jsonl <- function(path, records) {
  if (!length(records)) return(invisible(path))
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite is required to store JSONL")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  lines <- vapply(records, function(rec) {
    jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", digits = 6)
  }, character(1))
  cat(paste0(lines, "\n"), file = path, append = file.exists(path), sep = "")
  invisible(path)
}

ynow_fni_stance_read_jsonl <- function(path) {
  if (!file.exists(path)) return(list())
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite is required to read JSONL")
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  lapply(lines, function(line) jsonlite::fromJSON(line, simplifyVector = FALSE))
}

#' Full accumulate pass. Ingest stays on ynow_ec_transcript_ingest (preferred sources).
ynow_fni_stance_accumulate_run <- function(seed = 20261202L,
                                           n_per = 2L,
                                           out_path = file.path(
                                             "data", "fni_stance_accumulate",
                                             sprintf("run_%s.jsonl", as.integer(seed))
                                           ),
                                           force = TRUE,
                                           sleep_sec = 1) {
  if (!exists("ynow_ec_transcript_ingest", mode = "function")) {
    stop("ynow_ec_transcript_ingest is not loaded")
  }
  tickers <- ynow_fni_stance_draw_tickers(seed, n_per)
  if (file.exists(out_path)) unlink(out_path)
  ynow_fni_stance_append_jsonl(out_path, list(list(
    type = "run",
    seed = as.integer(seed),
    n_per = as.integer(n_per),
    tickers = tickers,
    lexicon_version = if (exists(".YNOW_FNI_LEXICON_VERSION")) .YNOW_FNI_LEXICON_VERSION else "",
    force = isTRUE(force)
  )))
  for (tk in tickers) {
    message("FNI stance accumulate: ", tk)
    pkg <- tryCatch(
      ynow_ec_transcript_ingest(tk, force = isTRUE(force)),
      error = function(e) {
        list(
          ok = FALSE,
          ticker = tk,
          empty_reason = conditionMessage(e),
          transcript_text = ""
        )
      }
    )
    rec <- ynow_fni_stance_accumulate_package(pkg, seed = seed)
    ynow_fni_stance_append_jsonl(out_path, list(rec))
    if (is.finite(sleep_sec) && sleep_sec > 0) Sys.sleep(sleep_sec)
  }
  docs <- Filter(function(r) identical(r$type %||% "", "document"), ynow_fni_stance_read_jsonl(out_path))
  proposal <- ynow_fni_stance_score_records(docs)
  proposal$seed <- as.integer(seed)
  proposal$tickers <- tickers
  proposal$out_path <- normalizePath(out_path, winslash = "/", mustWork = FALSE)
  prop_path <- sub("\\.jsonl$", "_proposals.json", out_path)
  if (requireNamespace("jsonlite", quietly = TRUE)) {
    jsonlite::write_json(proposal, prop_path, auto_unbox = TRUE, pretty = TRUE, null = "null", force = TRUE)
    proposal$proposals_path <- normalizePath(prop_path, winslash = "/", mustWork = FALSE)
  }
  proposal
}
