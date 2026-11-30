# ==========================================
# FNI traditional pipeline orchestrator (no AI)
# ==========================================
# Full design: docs/financial-narrative-traditional.md
# Stages: ingest → normalize → segment → associate → aggregate
# Phase 1: source plumbing + stage scaffolding wired end-to-end.
# Do not collapse stages into a one-shot keyword shortcut.

.YNOW_FNI_PIPELINE_VERSION <- "fni-pipeline-3"

.ynow_fni_pipe_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

#' Empty stage status board for UI / tests.
ynow_fni_pipeline_stage_board <- function() {
  list(
    ingest = list(status = "pending"),
    normalize = list(status = "pending"),
    segment = list(status = "pending"),
    associate = list(status = "pending"),
    matrix = list(status = "pending", ui_hidden = TRUE),
    aggregate = list(status = "pending")
  )
}

#' Run full traditional qualitative pipeline on one text body.
#' @param raw_text transcript / paste / catalog body
#' @param ingest_meta optional provenance from earnings_call_transcript_ingest
ynow_fni_pipeline_run <- function(raw_text,
                                  locale = "en",
                                  period = "",
                                  source_label = "",
                                  industry_key = "",
                                  ingest_meta = NULL) {
  locale <- if (identical(as.character(locale)[1], "zh-TW")) "zh-TW" else "en"
  board <- ynow_fni_pipeline_stage_board()
  raw <- as.character(raw_text %||% "")[1]

  # --- ingest provenance (text already fetched by caller / P1 ingest) ---
  board$ingest <- list(
    status = if (nzchar(trimws(raw))) "ok" else "empty",
    source_id = .ynow_fni_pipe_chr(ingest_meta$source_id),
    credibility = .ynow_fni_pipe_chr(ingest_meta$credibility),
    cache_hit = isTRUE(ingest_meta$cache_hit),
    url = .ynow_fni_pipe_chr(ingest_meta$url)
  )
  if (!nzchar(trimws(raw))) {
    return(list(
      ok = FALSE,
      error = "empty_text",
      message = "No transcript text for pipeline.",
      pipeline_version = .YNOW_FNI_PIPELINE_VERSION,
      stages = board,
      result = NULL
    ))
  }

  # --- D normalize ---
  norm <- ynow_fni_stage_normalize(raw, language = locale)
  board$normalize <- list(
    status = norm$status %||% if (isTRUE(norm$ok)) "ok" else "empty",
    version = norm$version,
    meta = norm$meta
  )
  if (!isTRUE(norm$ok)) {
    return(list(
      ok = FALSE,
      error = "normalize_failed",
      message = "Normalize stage produced empty text.",
      pipeline_version = .YNOW_FNI_PIPELINE_VERSION,
      stages = board,
      result = NULL
    ))
  }

  # --- E segment ---
  seg <- ynow_fni_stage_segment(norm$normalized_text)
  board$segment <- list(
    status = seg$status %||% if (isTRUE(seg$ok)) "ok" else "empty",
    version = seg$version,
    paragraph_count = length(seg$paragraphs %||% list())
  )
  if (!isTRUE(seg$ok)) {
    return(list(
      ok = FALSE,
      error = "segment_failed",
      message = "Paragraph segment stage produced no paragraphs.",
      pipeline_version = .YNOW_FNI_PIPELINE_VERSION,
      stages = board,
      result = NULL
    ))
  }

  # --- F associate (詞庫／關聯庫) ---
  ikey <- if (exists("ynow_fni_resolve_industry_key", mode = "function")) {
    ynow_fni_resolve_industry_key(
      industry_key = industry_key,
      ticker = ingest_meta$ticker %||% "",
      market_mode = ingest_meta$market_mode %||% ingest_meta$market,
      statements = ingest_meta$statements
    )
  } else {
    .ynow_fni_pipe_chr(industry_key)
  }
  lexicon <- ynow_fni_lexicon_load(
    industry_key = ikey,
    ticker = ingest_meta$ticker %||% "",
    market_mode = ingest_meta$market_mode %||% ingest_meta$market,
    statements = ingest_meta$statements
  )
  assoc <- ynow_fni_stage_associate(seg$paragraphs, lexicon = lexicon)
  board$associate <- list(
    status = assoc$status %||% "ok",
    version = assoc$version,
    active_count = assoc$active_count %||% 0L,
    lexicon_version = assoc$lexicon_version
  )

  # --- F₂ association matrix + probability compare (UI-hidden) ---
  mx <- ynow_fni_stage_matrix_build(
    assoc,
    period = period,
    doc_id = paste(source_label, period, sep = ":"),
    lexicon = lexicon
  )
  mx <- ynow_fni_stage_matrix_compare(mx)
  export_path <- if (exists("ynow_fni_matrix_export", mode = "function")) {
    ynow_fni_matrix_export(mx)
  } else {
    ""
  }
  board$matrix <- list(
    status = mx$status %||% "ok",
    version = mx$version %||% .YNOW_FNI_ASSOC_MATRIX_VERSION,
    ui_hidden = TRUE,
    node_count = length(mx$nodes %||% list()),
    edge_count = length(mx$edges %||% list()),
    compare_count = length(mx$compares %||% list()),
    industry_key = .ynow_fni_pipe_chr(lexicon$industry_key)
  )

  # --- G aggregate (uses association rows; matrix ranks available for confidence) ---
  agg <- ynow_fni_stage_aggregate(
    assoc,
    normalized_text = norm$normalized_text,
    locale = locale,
    period = period,
    source_label = source_label,
    matrix = mx
  )
  board$aggregate <- list(
    status = agg$status %||% "ok",
    version = agg$version,
    finding_count = length(agg$findings %||% list())
  )

  list(
    ok = TRUE,
    error = "",
    message = "",
    pipeline_version = .YNOW_FNI_PIPELINE_VERSION,
    stages = board,
    normalized_text = norm$normalized_text,
    paragraphs = seg$paragraphs,
    association = assoc,
    # Matrix retained on pipeline object for engine/tests — not for default UI.
    assoc_matrix = mx,
    matrix_export_path = export_path,
    lexicon_validation = ynow_fni_lexicon_validate(lexicon),
    result = list(
      ok = TRUE,
      summary = agg$summary,
      findings = agg$findings,
      order_pack = agg$order_pack,
      mode = "traditional_pipeline",
      model = "rule_based_lexicon",
      prompt_version = .YNOW_FNI_PIPELINE_VERSION,
      stages = board,
      # Keep matrix off the user-facing result surface by default.
      assoc_matrix_ui_hidden = TRUE
    )
  )
}

#' Analyze one FNI source via full traditional pipeline (replaces thin shortcut).
ynow_fni_analyze_traditional_pipeline <- function(source = list(),
                                                  locale = "en",
                                                  force = FALSE) {
  locale <- if (identical(as.character(locale)[1], "zh-TW")) "zh-TW" else "en"
  ingested <- ynow_fni_ingest(source)
  doc <- ingested$doc
  if (!isTRUE(doc$ok)) {
    return(list(
      ok = FALSE,
      error = doc$error %||% "ingest_failed",
      message = doc$message %||% "Could not extract text from the document.",
      provenance = ingested$provenance,
      result = NULL,
      cache_hit = FALSE,
      stages = ynow_fni_pipeline_stage_board()
    ))
  }
  key <- ynow_fni_cache_key(
    content_hash = ingested$content_hash,
    model = "rule_based_lexicon",
    prompt_version = .YNOW_FNI_PIPELINE_VERSION,
    locale = locale,
    ticker = source$ticker %||% "",
    period = source$period %||% "",
    extra = source$industry_key %||% ""
  )
  if (!isTRUE(force)) {
    cached <- ynow_fni_cache_get(key)
    if (is.list(cached) && isTRUE(cached$ok)) {
      cached$cache_hit <- TRUE
      cached$cache_key <- key
      return(cached)
    }
  }
  pipe <- ynow_fni_pipeline_run(
    doc$text,
    locale = locale,
    period = source$period %||% "",
    source_label = source$filename %||% ingested$provenance$filename %||% "source",
    industry_key = source$industry_key %||% "",
    ingest_meta = list(
      source_id = source$source_id %||% source$kind %||% "",
      credibility = source$credibility %||% "",
      url = source$url %||% "",
      cache_hit = FALSE,
      ticker = source$ticker %||% "",
      market_mode = source$market %||% source$market_mode %||% "",
      statements = source$statements
    )
  )
  out <- list(
    ok = isTRUE(pipe$ok),
    error = pipe$error %||% "",
    message = pipe$message %||% "",
    provenance = ingested$provenance,
    result = pipe$result,
    extracted_text = pipe$normalized_text %||% doc$text,
    stages = pipe$stages,
    association = pipe$association,
    pipeline_version = .YNOW_FNI_PIPELINE_VERSION,
    cache_hit = FALSE,
    cache_key = key,
    mode = "traditional_pipeline"
  )
  if (isTRUE(out$ok)) ynow_fni_cache_put(key, out)
  out
}
