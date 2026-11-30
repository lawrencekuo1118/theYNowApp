# ==========================================
# FNI paragraph association (workflow stage F)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4.2
# Trigger → scan whole paragraph → entities / industry nouns / stance.
# Phase 3 completes gazetteer + industry packages; Phase 1 ships the
# paragraph-scoped algorithm shell so aggregation is not short-circuited.

.YNOW_FNI_ASSOCIATE_VERSION <- "associate-1"

.ynow_fni_as_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_fni_as_match_triggers <- function(para_text, triggers) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  for (tr in triggers %||% list()) {
    pat <- .ynow_fni_as_chr(tr$pattern)
    if (!nzchar(pat)) next
    ok <- tryCatch(
      grepl(pat, txt, perl = TRUE, ignore.case = TRUE),
      error = function(e) grepl(pat, txt, fixed = TRUE)
    )
    if (isTRUE(ok)) {
      hits[[length(hits) + 1L]] <- list(
        id = .ynow_fni_as_chr(tr$id),
        category = .ynow_fni_as_chr(tr$category, "mention"),
        pattern = pat
      )
    }
  }
  hits
}

.ynow_fni_as_match_stance <- function(para_text, stance) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  for (st in stance %||% list()) {
    term <- .ynow_fni_as_chr(st$term)
    if (!nzchar(term)) next
    hit <- grepl(term, txt, fixed = TRUE)
    if (!isTRUE(hit) && grepl("^[A-Za-z]", term)) {
      hit <- grepl(tolower(term), tolower(txt), fixed = TRUE)
    }
    if (!isTRUE(hit)) next
    hits[[length(hits) + 1L]] <- list(
      term = term,
      polarity = .ynow_fni_as_chr(st$polarity, "neutral"),
      intensity = .ynow_fni_as_chr(st$intensity, "mid")
    )
  }
  if (!length(hits)) return(list())
  seen <- character(0)
  out <- list()
  for (h in hits) {
    if (h$term %in% seen) next
    seen <- c(seen, h$term)
    out[[length(out) + 1L]] <- h
  }
  out
}

.ynow_fni_as_match_role_cues <- function(para_text, role_cues) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  for (rc in role_cues %||% list()) {
    pat <- .ynow_fni_as_chr(rc$pattern)
    if (!nzchar(pat)) next
    ok <- tryCatch(
      grepl(pat, txt, perl = TRUE, ignore.case = TRUE),
      error = function(e) FALSE
    )
    if (isTRUE(ok)) {
      hits[[length(hits) + 1L]] <- list(
        pattern = pat,
        role = .ynow_fni_as_chr(rc$role, "unknown")
      )
    }
  }
  hits
}

#' Heuristic company / 法人 name harvest inside one paragraph (P3 gazetteer later).
.ynow_fni_as_heuristic_entities <- function(para_text) {
  txt <- as.character(para_text %||% "")[1]
  out <- list()
  # TW / CJK proper-noun-ish sequences (PCRE \x{...} ranges).
  zh <- gregexpr(
    "[\\x{4E00}-\\x{9FFF}]{2,12}(?:公司|集團|控股|半導體|電子|科技|電機|光電)?",
    txt,
    perl = TRUE
  )
  if (zh[[1]][1] > 0) {
    hits <- unique(regmatches(txt, zh)[[1]])
    # Filter ultra-generic
    stop_zh <- c("主要客戶", "供應商", "本公司", "貴公司", "管理層", "法人", "分析師")
    hits <- hits[!hits %in% stop_zh]
    hits <- hits[nchar(hits) >= 2L]
    for (nm in utils::head(hits, 8L)) {
      out[[length(out) + 1L]] <- list(
        name = nm,
        role_hint = "unknown",
        cue = "heuristic_cjk",
        source = "heuristic"
      )
    }
  }
  # Latin Capitalised multi-token names (Apple, Taiwan Semiconductor).
  en <- gregexpr(
    "\\b[A-Z][A-Za-z0-9&.'\\-]{1,40}(?:\\s+[A-Z][A-Za-z0-9&.'\\-]{1,40}){0,3}\\b",
    txt,
    perl = TRUE
  )
  if (en[[1]][1] > 0) {
    hits <- unique(regmatches(txt, en)[[1]])
    stop_en <- c(
      "The", "We", "Our", "In", "On", "And", "For", "CEO", "CFO", "Q", "QA",
      "Slide", "CapEx", "USD", "GAAP"
    )
    hits <- hits[!hits %in% stop_en]
    for (nm in utils::head(hits, 8L)) {
      out[[length(out) + 1L]] <- list(
        name = nm,
        role_hint = "unknown",
        cue = "heuristic_en",
        source = "heuristic"
      )
    }
  }
  out
}

.ynow_fni_as_apply_roles <- function(entities, role_cue_hits) {
  if (!length(entities)) return(list())
  # If paragraph has a single dominant role cue, bias unknowns.
  roles <- unique(vapply(role_cue_hits, function(r) r$role, character(1)))
  roles <- roles[nzchar(roles) & roles != "unknown"]
  bias <- if (length(roles) == 1L) roles[[1]] else ""
  lapply(entities, function(e) {
    if (identical(.ynow_fni_as_chr(e$role_hint, "unknown"), "unknown") && nzchar(bias)) {
      e$role_hint <- bias
      e$cue <- paste(e$cue %||% "", "role_cue_bias", sep = "|")
    }
    e
  })
}

#' Associate one paragraph (trigger → full paragraph scan).
ynow_fni_associate_paragraph <- function(para, lexicon) {
  text <- .ynow_fni_as_chr(para$text)
  triggers <- .ynow_fni_as_match_triggers(text, lexicon$triggers %||% list())
  if (!length(triggers)) {
    return(list(
      para_id = .ynow_fni_as_chr(para$para_id),
      triggers = list(),
      entities = list(),
      industry_hits = list(),
      stance = list(),
      evidence_quote = "",
      categories = character(0),
      status = "no_trigger"
    ))
  }
  stance <- .ynow_fni_as_match_stance(text, lexicon$stance %||% list())
  role_cues <- .ynow_fni_as_match_role_cues(text, lexicon$role_cues %||% list())
  entities <- .ynow_fni_as_heuristic_entities(text)
  # P3: merge lexicon$entities gazetteer + industry_nouns here.
  entities <- .ynow_fni_as_apply_roles(entities, role_cues)
  cats <- unique(vapply(triggers, function(t) t$category, character(1)))
  quote <- text
  if (nchar(quote) > 420L) quote <- substr(quote, 1L, 420L)
  list(
    para_id = .ynow_fni_as_chr(para$para_id),
    section_hint = .ynow_fni_as_chr(para$section_hint, "unknown"),
    triggers = triggers,
    entities = entities,
    industry_hits = list(), # P3
    stance = stance,
    role_cues = role_cues,
    evidence_quote = quote,
    categories = cats,
    status = "ok"
  )
}

#' Stage F — run association over all paragraphs.
ynow_fni_stage_associate <- function(paragraphs, lexicon = NULL) {
  if (is.null(lexicon)) {
    lexicon <- if (exists("ynow_fni_lexicon_load", mode = "function")) {
      ynow_fni_lexicon_load()
    } else {
      list(triggers = list(), stance = list(), role_cues = list())
    }
  }
  paras <- paragraphs %||% list()
  rows <- lapply(paras, function(p) ynow_fni_associate_paragraph(p, lexicon))
  active <- Filter(function(r) identical(r$status, "ok"), rows)
  list(
    ok = TRUE,
    stage = "associate",
    version = .YNOW_FNI_ASSOCIATE_VERSION,
    status = if (length(active)) "ok" else "no_associations",
    rows = rows,
    active_count = length(active),
    lexicon_version = .ynow_fni_as_chr(lexicon$version),
    meta = list(
      paragraph_count = length(paras),
      trigger_armed = length(active)
    )
  )
}
