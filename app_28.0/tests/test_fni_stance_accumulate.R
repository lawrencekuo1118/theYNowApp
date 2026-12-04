#!/usr/bin/env Rscript
# Stance accumulate + disclosed IR cues. No LLM. No network.
# Run: cd app_28.0 && Rscript tests/test_fni_stance_accumulate.R
Sys.setenv(
  YNOW_DEBUG_SKIP_PY = "1",
  YNOW_AI_QUAL_ENABLED = "0",
  YNOW_AI_QUAL_MOCK = "0"
)

app_dir <- if (file.exists("financial_narrative_lexicon.R")) {
  normalizePath(".", winslash = "/", mustWork = TRUE)
} else if (file.exists("../financial_narrative_lexicon.R")) {
  normalizePath("..", winslash = "/", mustWork = TRUE)
} else {
  stop("Cannot locate financial_narrative_lexicon.R")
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

source("earnings_call_keyword_lexicon.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_normalize.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_associate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_aggregate.R", local = TRUE, encoding = "UTF-8")
source("fni_stance_accumulate.R", local = TRUE, encoding = "UTF-8")

lex <- ynow_fni_lexicon_load()
check("lexicon version bumped", identical(lex$version, "lexicon-assoc-4"))
check("stance package keeps seeds and adds disclosed IR cues", {
  length(lex$stance) >= 32L
})
domains <- c("orders", "customer", "supply_chain", "performance", "guidance")
compounds <- Filter(function(s) identical(s$match, "compound"), lex$stance)
check("compound cues name a disclosed domain", {
  length(compounds) >= 9L && all(vapply(compounds, function(s) s$situation %in% domains, logical(1)))
})

hits_of <- function(text) .ynow_fni_as_match_stance(text, lex$stance)
has <- function(hits, term, polarity = NULL, situation = NULL) {
  any(vapply(hits, function(h) {
    identical(h$term, term) &&
      (is.null(polarity) || identical(h$polarity, polarity)) &&
      (is.null(situation) || identical(h$situation, situation))
  }, logical(1)))
}

h_up <- hits_of("營業收入 年增率 6.09%")
check("年增率 plus unsigned percent copies an up disclosure", {
  has(h_up, "perf_yoy_rate", "up", "performance") &&
    identical(h_up[[1]]$channel, "ir_slide")
})
check("年增率 label alone does not fire", length(hits_of("年增率")) == 0L)
check("年增率 with a minus copies down", {
  has(hits_of("營業利益 年增率 -0.59%"), "perf_yoy_rate", "down", "performance")
})
check("YoY unsigned percent copies up", has(hits_of("YoY 18.3%"), "yoy_qoq_rate", "up"))
check("YoY minus pts copies down", has(hits_of("YoY -0.2pts"), "yoy_qoq_rate", "down"))
glued_txt <- "QoQ\n0.1ptsYoY\n-0.2pts"
glued <- hits_of(glued_txt)
glued_spans <- function(pol) {
  unlist(lapply(glued, function(h) {
    if (!identical(h$polarity, pol)) return(character(0))
    vapply(h$spans, function(sp) substr(glued_txt, sp$start, sp$end), character(1))
  }), use.names = FALSE)
}
check("PDF-glued ptsYoY keeps both the unsigned pts and the signed YoY pts", {
  any(grepl("0.1pts", glued_spans("up"), fixed = TRUE)) &&
    any(grepl("-0.2pts", glued_spans("down"), fixed = TRUE)) &&
    !any(grepl("-0.2", glued_spans("up"), fixed = TRUE))
})
both <- hits_of("QoQ 10.4% YoY -0.2pts")
check("signed YoY and QoQ in one line keep both directions", {
  has(both, "yoy_qoq_rate", "up") && has(both, "yoy_qoq_rate", "down")
})

band <- hits_of("2026年第四季營運展望 合併營收：新台幣 2,101億 ~ 2,218億元")
check("營運展望 range stays a band and does not pick a side", {
  has(band, "guidance_revenue_band", "band", "guidance") &&
    !has(band, "guidance_revenue_band", "up") &&
    identical(.ynow_fni_ag_polarity_from_stance(band), "neutral")
})
check("毛利率 ± band stays a band", {
  has(hits_of("合併毛利率：45% ± 1.5%"), "margin_pm_band", "band", "guidance")
})
check("signed ppts next to 毛利率 copies the sign", {
  has(hits_of("營業毛利率 33.45% 33.49% -0.04 ppts"), "margin_ppts", "down", "performance")
})
check("unsigned ppts do not fire", length(hits_of("營業毛利率 0.04 ppts")) == 0L)
cagr <- hits_of("5年CAGR 8.41%")
check("CAGR percent copies up and keeps the multi-year horizon", {
  has(cagr, "cagr_rate", "up", "performance") && identical(cagr[[1]]$horizon, "multi_year")
})
check("percent then YoY copies the printed sign", {
  has(hits_of("外幣放款 +53% YoY"), "yoy_qoq_rate", "up", "performance") &&
    has(hits_of("(+111% YoY)"), "yoy_qoq_rate", "up") &&
    has(hits_of("(-2.0% YoY)"), "yoy_qoq_rate", "down")
})
check("年成長 plus percent is a disclosed rate, the word alone is not", {
  has(hits_of("外幣放款年成長53%"), "perf_annual_growth", "up", "performance") &&
    length(hits_of("年成長力道")) == 0L
})
check("YoY提升 copies the disclosed direction word", {
  has(hits_of("3Q26淨利差YoY提升8bps"), "yoy_qoq_lift", "up", "performance")
})

check("8-K emerging growth company does not become stance", {
  length(hits_of("the Registrant is an emerging growth company as defined in Rule 405.")) == 0L
})
check("cash-flow 增加(減少) does not become stance", {
  length(hits_of("本期現金及約當現金增加(減少)數")) == 0L
})
check("bare 下降 on an ESG line does not become stance", {
  length(hits_of("排放密集度每年下降1%")) == 0L
})
check("mood word without a disclosed topic does not fire", {
  length(hits_of("我們感到樂觀。")) == 0L &&
    length(hits_of("We are optimistic about the weather.")) == 0L
})
check("在手訂單增強 is an orders disclosure", {
  has(hits_of("本季在手訂單增強。"), "增強", "stronger", "orders")
})
check("客戶趨緩 is a customer disclosure", {
  has(hits_of("主要客戶需求趨緩。"), "趨緩", "weaker", "customer")
})
check("供應商疲弱 is a supply-chain disclosure", {
  has(hits_of("供應商供貨疲弱。"), "疲弱", "weaker", "supply_chain")
})
check("confident stays on the disclosed guidance word", {
  has(hits_of("We remain confident on guidance."), "confident", "confident", "guidance")
})

fix <- file.path(app_dir, "data/fni_stance_accumulate/fixtures/sample_paragraphs.jsonl")
check("fixture sample is present", file.exists(fix))
recs <- ynow_fni_stance_read_jsonl(fix)
sc <- ynow_fni_stance_score_records(recs, lexicon = lex)
ids <- vapply(sc$lexicon_hits, function(h) paste(h$id, h$polarity, sep = ":"), character(1))
check("fixture score sees disclosed 年增率 YoY band ppts CAGR", {
  sc$documents == 3L &&
    "perf_yoy_rate:up" %in% ids &&
    "yoy_qoq_rate:up" %in% ids &&
    "yoy_qoq_rate:down" %in% ids &&
    "guidance_revenue_band:band" %in% ids &&
    "margin_ppts:down" %in% ids &&
    "cagr_rate:up" %in% ids
})
check("fixture score does not land emerging growth or 增加(減少)", {
  !any(grepl("growth|增加|減少|下降", ids))
})
watch_ids <- vapply(sc$watch_hits, function(h) h$id, character(1))
check("watch catalog flags the 8-K growth checkbox as a reject", {
  "reject_emerging_growth" %in% watch_ids && "reject_bare_growth" %in% watch_ids
})
yoy <- Filter(function(h) identical(h$id, "perf_yoy_rate") && identical(h$polarity, "up"), sc$lexicon_hits)
check("score is frequency times source credibility", {
  length(yoy) == 1L && abs(yoy[[1]]$score - 0.55 * 4) < 1e-9
})

draw1 <- ynow_fni_stance_draw_tickers(20261202L, 2L)
draw2 <- ynow_fni_stance_draw_tickers(20261202L, 2L)
check("seeded strata draw is stable and covers US and TW", {
  identical(draw1, draw2) && length(draw1) == 8L && length(unique(draw1)) == 8L &&
    any(grepl("\\.TW$", draw1)) && any(!grepl("\\.TW$", draw1))
})

message(sprintf("PASS %d  FAIL %d", ok, bad))
if (bad > 0L) quit(status = 1)
quit(status = 0)
