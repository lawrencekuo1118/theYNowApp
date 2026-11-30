# ==========================================
# FNI 詞庫／關聯庫 schema + loaders (workflow stage F input)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4
# Phase 3 fills packages; Phase 1 ships versioned schema + seed bridge
# from earnings_call_keyword_lexicon.R so later stages are not redesigned.

.YNOW_FNI_LEXICON_VERSION <- "lexicon-assoc-1"

.ynow_fni_lex_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

#' Empty 詞庫／關聯庫 shell (all packages present).
ynow_fni_lexicon_empty <- function() {
  list(
    version = .YNOW_FNI_LEXICON_VERSION,
    schema = c(
      "triggers", "role_cues", "entities", "industry_nouns",
      "stance", "associations", "assoc_matrix", "traps"
    ),
    triggers = list(),
    role_cues = list(),
    entities = list(),
    industry_nouns = list(),
    stance = list(),
    associations = list(),
    # Full vocabulary association matrix lives in pipeline F₂ (UI-hidden).
    assoc_matrix = list(
      ui_hidden = TRUE,
      version = "assoc-matrix-1",
      note = "Engine-internal; see financial_narrative_assoc_matrix.R"
    ),
    traps = list(),
    seed_note = "empty"
  )
}

#' Built-in stance seed (zh-TW + en-US) — adjectives / direction / confidence.
.ynow_fni_lexicon_stance_seed <- function() {
  row <- function(term, lang, polarity, intensity = "mid") {
    list(term = term, lang = lang, polarity = polarity, intensity = intensity)
  }
  list(
    row("上漲", "zh-TW", "up"),
    row("下跌", "zh-TW", "down"),
    row("上升", "zh-TW", "up"),
    row("下滑", "zh-TW", "down"),
    row("成長", "zh-TW", "up"),
    row("衰退", "zh-TW", "down"),
    row("信心", "zh-TW", "confident"),
    row("審慎", "zh-TW", "cautious"),
    row("樂觀", "zh-TW", "confident"),
    row("趨緩", "zh-TW", "weaker"),
    row("增強", "zh-TW", "stronger"),
    row("疲弱", "zh-TW", "weaker"),
    row("改善", "zh-TW", "up"),
    row("惡化", "zh-TW", "down"),
    row("accelerate", "en", "stronger"),
    row("softening", "en", "weaker"),
    row("soften", "en", "weaker"),
    row("confident", "en", "confident"),
    row("cautious", "en", "cautious"),
    row("optimistic", "en", "confident"),
    row("headwind", "en", "down"),
    row("tailwind", "en", "up"),
    row("improved", "en", "up"),
    row("declined", "en", "down"),
    row("increased", "en", "up"),
    row("decreased", "en", "down")
  )
}

#' Role-cue seed (bias entity role inside a paragraph).
.ynow_fni_lexicon_role_cue_seed <- function() {
  list(
    list(pattern = "主要客戶", role = "customer", lang = "zh-TW"),
    list(pattern = "客戶", role = "customer", lang = "zh-TW"),
    list(pattern = "向.{0,12}採購", role = "upstream", lang = "zh-TW"),
    list(pattern = "供應商", role = "upstream", lang = "zh-TW"),
    list(pattern = "上游", role = "upstream", lang = "zh-TW"),
    list(pattern = "(?i)\\bcustomers?\\b", role = "customer", lang = "en"),
    list(pattern = "(?i)\\bsuppliers?\\b", role = "upstream", lang = "en"),
    list(pattern = "(?i)\\bupstream\\b", role = "upstream", lang = "en")
  )
}

#' Bridge triggers from earnings_call_keyword_lexicon (orders/suppliers/customers).
.ynow_fni_lexicon_triggers_from_ec <- function() {
  out <- list()
  if (!exists("ynow_ec_keyword_lexicon", mode = "function")) return(out)
  lex <- tryCatch(ynow_ec_keyword_lexicon(), error = function(e) NULL)
  if (!is.list(lex)) return(out)
  add_items <- function(bucket, category) {
    items <- bucket$items %||% list()
    for (it in items) {
      pat <- .ynow_fni_lex_chr(it$pat %||% it$pattern)
      if (!nzchar(pat)) next
      out[[length(out) + 1L]] <<- list(
        id = paste(category, length(out) + 1L, sep = "_"),
        category = category,
        pattern = pat,
        kind = .ynow_fni_lex_chr(it$kind, "mention"),
        lang = "mixed"
      )
    }
  }
  add_items(lex$orders %||% list(), "order")
  add_items(lex$suppliers %||% list(), "supplier")
  add_items(lex$customers %||% list(), "customer")
  # Guidance / CapEx light triggers (explicit — not only EC order focus).
  for (t in c("指引", "展望", "guidance", "outlook", "資本支出", "CapEx", "capex")) {
    out[[length(out) + 1L]] <- list(
      id = paste0("outlook_", t),
      category = if (grepl("(?i)capex|資本支出", t, perl = TRUE)) "capex" else "outlook",
      pattern = t,
      kind = "mention",
      lang = "mixed"
    )
  }
  out
}

#' Load 詞庫／關聯庫 (seed + EC bridge). Entity/industry packages fill in P3.
ynow_fni_lexicon_load <- function(industry_key = "") {
  lex <- ynow_fni_lexicon_empty()
  lex$triggers <- .ynow_fni_lexicon_triggers_from_ec()
  lex$role_cues <- .ynow_fni_lexicon_role_cue_seed()
  lex$stance <- .ynow_fni_lexicon_stance_seed()
  lex$entities <- list() # P3 gazetteer
  lex$industry_nouns <- list() # P3 — keyed by industry_key; no ticker branches
  lex$associations <- list()
  lex$industry_key <- .ynow_fni_lex_chr(industry_key)
  lex$seed_note <- "ec_keyword_bridge+stance+role_cues"
  if (exists("ynow_ec_keyword_lexicon", mode = "function")) {
    ec <- tryCatch(ynow_ec_keyword_lexicon(), error = function(e) NULL)
    if (is.list(ec)) {
      lex$traps <- list(
        source = "earnings_call_keyword_lexicon",
        version = .ynow_fni_lex_chr(ec$version, "3")
      )
      lex$ec_lexicon_version <- .ynow_fni_lex_chr(ec$version, "3")
    }
  }
  lex
}

#' Schema self-check for tests / pipeline readiness.
ynow_fni_lexicon_validate <- function(lex) {
  if (!is.list(lex)) return(list(ok = FALSE, reason = "not_a_list"))
  need <- c(
    "version", "triggers", "role_cues", "entities",
    "industry_nouns", "stance", "associations", "assoc_matrix", "traps"
  )
  missing <- need[!need %in% names(lex)]
  if (length(missing)) {
    return(list(ok = FALSE, reason = paste("missing", paste(missing, collapse = ","))))
  }
  list(
    ok = TRUE,
    reason = "",
    trigger_count = length(lex$triggers %||% list()),
    stance_count = length(lex$stance %||% list()),
    role_cue_count = length(lex$role_cues %||% list()),
    entity_count = length(lex$entities %||% list()),
    industry_noun_count = length(lex$industry_nouns %||% list())
  )
}
