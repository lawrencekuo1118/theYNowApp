# ==========================================
# FNI normalize + paragraph segment (workflow stages D–E)
# ==========================================
# Full design: docs/financial-narrative-traditional.md
# Phase 2 implements robustness; Phase 1 ships callable scaffolding
# so associate/aggregate never run on an undifferentiated bag-of-lines
# without going through these stages.

.YNOW_FNI_NORMALIZE_VERSION <- "normalize-1"

.ynow_fni_norm_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

#' Drop known memo/UI boilerplate (allow-listed only).
.ynow_fni_norm_drop_boilerplate <- function(text) {
  txt <- as.character(text %||% "")[1]
  if (!nzchar(txt)) return(list(text = "", removed = character(0)))
  removed <- character(0)
  pats <- c(
    "^\\s*文章內容僅供參考[^。\n]*。\\s*",
    "(?i)\\s*forward[- ]looking statements?[^.\\n]*[.\\n]"
  )
  for (p in pats) {
    if (grepl(p, txt, perl = TRUE)) {
      removed <- c(removed, p)
      txt <- sub(p, " ", txt, perl = TRUE)
    }
  }
  list(text = txt, removed = removed)
}

#' Language hint from character classes (UI doc_lang still wins).
.ynow_fni_norm_lang_hint <- function(text) {
  txt <- as.character(text %||% "")[1]
  if (!nzchar(txt)) return("en")
  # CJK Unified Ideographs
  cjk <- nchar(gsub("[^\u4E00-\u9FFF]", "", txt, perl = TRUE))
  latin <- nchar(gsub("[^A-Za-z]", "", txt, perl = TRUE))
  if (cjk >= 20L && cjk >= latin) "zh-TW" else "en"
}

#' Stage D — transcript normalize.
#' @return list(ok, normalized_text, meta, version, stage)
ynow_fni_stage_normalize <- function(raw_text, language = "") {
  raw <- as.character(raw_text %||% "")[1]
  if (!nzchar(trimws(raw))) {
    return(list(
      ok = FALSE,
      stage = "normalize",
      version = .YNOW_FNI_NORMALIZE_VERSION,
      normalized_text = "",
      meta = list(error = "empty_raw"),
      status = "empty"
    ))
  }
  txt <- gsub("\r\n?", "\n", raw, perl = TRUE)
  txt <- gsub("\u00A0", " ", txt, fixed = TRUE)
  txt <- gsub("\u3000", " ", txt, fixed = TRUE)
  # Preserve speaker-like prefixes; collapse horizontal whitespace only.
  txt <- gsub("[ \t]+", " ", txt, perl = TRUE)
  # Slide / page sentinels for segmenter.
  txt <- gsub("(?i)\\bslide\\s*\\d+\\b", "\n¶SLIDE¶\n", txt, perl = TRUE)
  txt <- gsub("第\\s*\\d+\\s*頁", "\n¶SLIDE¶\n", txt, perl = TRUE)
  txt <- gsub("(?m)^\\s*-{3,}\\s*$", "\n¶SLIDE¶\n", txt, perl = TRUE)
  bp <- .ynow_fni_norm_drop_boilerplate(txt)
  txt <- bp$text
  txt <- gsub("\n{3,}", "\n\n", txt, perl = TRUE)
  txt <- trimws(txt)
  lang_hint <- .ynow_fni_norm_chr(language)
  if (!nzchar(lang_hint)) lang_hint <- .ynow_fni_norm_lang_hint(txt)
  list(
    ok = nzchar(txt),
    stage = "normalize",
    version = .YNOW_FNI_NORMALIZE_VERSION,
    normalized_text = txt,
    status = if (nzchar(txt)) "ok" else "empty",
    meta = list(
      boilerplate_removed = bp$removed,
      lang_hint = lang_hint,
      char_count = nchar(txt),
      speaker_lines_kept = TRUE
    )
  )
}

#' Stage E — paragraph segment (association unit).
#' @return list(ok, paragraphs, version, stage, status)
ynow_fni_stage_segment <- function(normalized_text) {
  txt <- as.character(normalized_text %||% "")[1]
  empty <- list(
    ok = FALSE,
    stage = "segment",
    version = .YNOW_FNI_NORMALIZE_VERSION,
    paragraphs = list(),
    status = "empty"
  )
  if (!nzchar(trimws(txt))) return(empty)

  # Hard split on slide / Q&A banners first.
  txt2 <- gsub(
    "(?i)(question[- ]and[- ]answer(?:\\s+session)?|\\bQ\\s*&\\s*A\\b|問答(?:時間|環節)?)",
    "\n¶QA¶\n",
    txt,
    perl = TRUE
  )
  blocks <- unlist(strsplit(txt2, "\n\\s*\n+", perl = TRUE))
  paragraphs <- list()
  cursor <- 1L
  section <- "presentation"
  for (b in blocks) {
    b <- trimws(b)
    if (!nzchar(b)) next
    if (grepl("¶QA¶", b, fixed = TRUE)) {
      section <- "qa"
      b <- trimws(gsub("¶QA¶", "", b, fixed = TRUE))
      if (!nzchar(b)) next
    }
    # Further split on slide sentinels inside a block.
    parts <- unlist(strsplit(b, "¶SLIDE¶", fixed = TRUE))
    for (p in parts) {
      p <- trimws(p)
      if (!nzchar(p)) next
      # Keep short orphans merged later conceptually; still emit if ≥ 1 char.
      start <- regexpr(p, txt, fixed = TRUE)[1]
      if (start < 1L) start <- cursor
      end <- start + nchar(p) - 1L
      paragraphs[[length(paragraphs) + 1L]] <- list(
        para_id = sprintf("p%04d", length(paragraphs) + 1L),
        char_start = as.integer(start),
        char_end = as.integer(end),
        text = p,
        section_hint = section
      )
      cursor <- end + 1L
    }
  }
  # Fallback: single paragraph = whole text.
  if (!length(paragraphs) && nzchar(txt)) {
    paragraphs <- list(list(
      para_id = "p0001",
      char_start = 1L,
      char_end = nchar(txt),
      text = txt,
      section_hint = "unknown"
    ))
  }
  list(
    ok = length(paragraphs) > 0L,
    stage = "segment",
    version = .YNOW_FNI_NORMALIZE_VERSION,
    paragraphs = paragraphs,
    status = if (length(paragraphs)) "ok" else "empty",
    meta = list(paragraph_count = length(paragraphs))
  )
}
