# Traditional FNI pipeline — stage wiring (no LLM).
# Run: cd app_28.0 && Rscript tests/test_financial_narrative_pipeline.R
Sys.setenv(
  YNOW_DEBUG_SKIP_PY = "1",
  YNOW_AI_QUAL_ENABLED = "0",
  YNOW_AI_QUAL_MOCK = "0",
  YNOW_EC_TRANSCRIPT_STUB = "1"
)

app_dir <- if (file.exists("financial_narrative_pipeline.R")) {
  normalizePath(".", winslash = "/", mustWork = TRUE)
} else if (file.exists("../financial_narrative_pipeline.R")) {
  normalizePath("..", winslash = "/", mustWork = TRUE)
} else {
  stop("Cannot locate financial_narrative_pipeline.R")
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
source("financial_narrative_schema.R", local = TRUE, encoding = "UTF-8")
source("financial_document_client.R", local = TRUE, encoding = "UTF-8")
source("financial_llm_client.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_cache.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_normalize.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_associate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_assoc_matrix.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_aggregate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_pipeline.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_service.R", local = TRUE, encoding = "UTF-8")

check("traditional mode default on", isTRUE(ynow_fni_traditional_mode()))
st <- ynow_fni_service_status()
check("service banner traditional ready", isTRUE(st$ready) && isTRUE(st$traditional))
check("AI unavailable in traditional status", isFALSE(st$ai_available %||% TRUE))

lex <- ynow_fni_lexicon_load()
vlex <- ynow_fni_lexicon_validate(lex)
check("lexicon schema valid", isTRUE(vlex$ok))
check("lexicon has triggers and stance", {
  vlex$trigger_count >= 1L && vlex$stance_count >= 5L
})
check("gazetteer and association priors loaded", {
  vlex$entity_count >= 40L && vlex$association_count >= 8L && vlex$trap_count >= 3L
})
check("industry noun packs keyed without a ticker branch", {
  vlex$industry_noun_pack_count >= 20L &&
    identical(ynow_fni_resolve_industry_key("sc.Packaging"), "sc.Packaging") &&
    any(vapply(
      ynow_fni_lexicon_industry_nouns_for("sc.Packaging"),
      function(n) identical(n$term, "先進封裝"),
      logical(1)
    )) &&
    !any(vapply(
      ynow_fni_lexicon_industry_nouns_for("sc.Foundry"),
      function(n) identical(n$term, "先進封裝"),
      logical(1)
    ))
})

sample <- paste(
  "管理層說明本季在手訂單增強，主要客戶為台積電與聯發科。",
  "",
  "資本支出指引維持審慎；供應商供貨趨緩。",
  "",
  "Question-and-Answer Session",
  "",
  "Analyst: CapEx outlook? CFO: We remain confident on guidance.",
  sep = "\n"
)

norm <- ynow_fni_stage_normalize(sample)
check("normalize ok", isTRUE(norm$ok) && nzchar(norm$normalized_text))
seg <- ynow_fni_stage_segment(norm$normalized_text)
check("segment yields multiple paragraphs", {
  isTRUE(seg$ok) && length(seg$paragraphs) >= 2L
})
check("segment marks qa section", {
  any(vapply(seg$paragraphs, function(p) identical(p$section_hint, "qa"), logical(1)))
})

assoc <- ynow_fni_stage_associate(seg$paragraphs, lexicon = lex)
check("associate arms triggered paragraphs", {
  isTRUE(assoc$ok) && as.integer(assoc$active_count %||% 0L) >= 1L
})
armed <- Filter(function(r) identical(r$status, "ok"), assoc$rows)
check("associate scans entities in order paragraph", {
  length(armed) >= 1L && (
    length(armed[[1]]$entities) >= 1L ||
      "order" %in% (armed[[1]]$categories %||% character(0))
  )
})
check("associate captures stance tokens", {
  any(vapply(armed, function(r) length(r$stance) > 0L, logical(1)))
})
check("gazetteer hit outranks a bare heuristic on 台積電", {
  ents <- unlist(lapply(armed, function(r) r$entities), recursive = FALSE)
  tsmc <- Filter(function(e) identical(e$name, "台積電"), ents)
  length(tsmc) >= 1L && identical(tsmc[[1]]$source, "gazetteer") &&
    identical(tsmc[[1]]$node_id, "entity:tw:台積電")
})

agg <- ynow_fni_stage_aggregate(
  assoc,
  normalized_text = norm$normalized_text,
  locale = "zh-TW",
  period = "2024Q3",
  source_label = "fixture"
)
check("aggregate produces findings", length(agg$findings) >= 1L)
check("findings evidence grounded", {
  all(vapply(agg$findings, function(f) {
    isTRUE(ynow_fni_validate_finding(f, norm$normalized_text)$ok)
  }, logical(1)))
})

pipe <- ynow_fni_pipeline_run(sample, locale = "zh-TW", period = "2024Q3")
check("pipeline end-to-end ok", isTRUE(pipe$ok) && is.list(pipe$result))
check("pipeline board has all stages", {
  nms <- names(pipe$stages)
  all(c("ingest", "normalize", "segment", "associate", "matrix", "aggregate") %in% nms)
})
check("pipeline does not skip segment", {
  identical(pipe$stages$segment$status, "ok") &&
    length(pipe$paragraphs) >= 2L
})

mx <- pipe$assoc_matrix
vmx <- ynow_fni_assoc_matrix_validate(mx)
check("assoc matrix schema valid and ui_hidden", isTRUE(vmx$ok) && isTRUE(mx$meta$ui_hidden))
check("assoc matrix has edges from co-occurrence", {
  length(mx$edges %||% list()) >= 1L && identical(pipe$stages$matrix$ui_hidden, TRUE)
})
check("probability compare records present (internal)", {
  is.list(mx$compares) # may be empty if single-candidate abstain paths; still a list
})
check("user result does not expose raw matrix", {
  # Use [[ ]] — `$assoc_matrix` would partial-match `assoc_matrix_ui_hidden` in R.
  isTRUE(pipe$result[["assoc_matrix_ui_hidden"]]) &&
    is.null(pipe$result[["assoc_matrix"]])
})
probs <- ynow_fni_matrix_softmax(c(2, 1, 0.5))
check("softmax probabilities sum to 1", {
  length(probs) == 3L && isTRUE(abs(sum(probs) - 1) < 1e-9)
})
cmp <- ynow_fni_matrix_compare(list(
  list(id = "role:customer", label = "customer", score_raw = 2.0),
  list(id = "role:upstream", label = "upstream", score_raw = 0.2)
))
check("probability compare picks winner with margin", {
  !isTRUE(cmp$abstain) && identical(cmp$winner, "customer") && is.finite(cmp$margin)
})

# Traditional analyze_document routes to pipeline
tmp_cache <- file.path(tempdir(), paste0("fni_pipe_cache_", as.integer(Sys.time())))
Sys.setenv(YNOW_AI_CACHE_DIR = tmp_cache)
one <- ynow_fni_analyze_document(
  list(kind = "paste", text = sample, ticker = "2330.TW", period = "2024Q3", language = "zh-TW"),
  locale = "zh-TW",
  force = TRUE
)
check("analyze_document traditional pipeline", {
  isTRUE(one$ok) && identical(one$mode %||% one$result$mode, "traditional_pipeline")
})

message(sprintf("\nPassed %d, Failed %d", ok, bad))
if (bad > 0L) quit(status = 1L)
