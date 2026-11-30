# ==========================================
# FNI 詞庫／關聯庫 schema + loaders (workflow stage F input)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4
# Packages: triggers, role_cues, entities (gazetteer), industry_nouns,
# stance, associations (prior edges), traps, matrix calibration priors.
# Seeded from earnings_call_keyword_lexicon.R and expanded — not a
# sentence-only order shortcut. Matrix scoring stays UI-hidden.

.YNOW_FNI_LEXICON_VERSION <- "lexicon-assoc-3"

.ynow_fni_lexicon_source_packs <- function() {
  if (exists("ynow_fni_lexicon_entity_gazetteer", mode = "function")) return(invisible(TRUE))
  filename <- "financial_narrative_lexicon_packs.R"
  candidates <- filename
  for (i in seq_len(sys.nframe())) {
    fr <- sys.frame(i)
    if (exists("ofile", envir = fr, inherits = FALSE)) {
      candidates <- c(
        file.path(dirname(get("ofile", envir = fr)), filename),
        candidates
      )
    }
  }
  candidates <- unique(c(candidates, file.path("app_28.0", filename)))
  hit <- candidates[file.exists(candidates)]
  if (!length(hit)) stop("Cannot source ", filename)
  # parent.frame() is the lexicon source env (or the loader's caller), not this helper's frame.
  source(hit[[1]], local = parent.frame(), encoding = "UTF-8")
  invisible(TRUE)
}
.ynow_fni_lexicon_source_packs()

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
    list(pattern = "(?i)\\bupstream\\b", role = "upstream", lang = "en"),
    list(pattern = "供應給", role = "customer", lang = "zh-TW"),
    list(pattern = "出貨給", role = "customer", lang = "zh-TW"),
    list(pattern = "銷售予", role = "customer", lang = "zh-TW"),
    list(pattern = "採購自", role = "upstream", lang = "zh-TW"),
    list(pattern = "同業", role = "peer", lang = "zh-TW"),
    list(pattern = "競爭對手", role = "peer", lang = "zh-TW"),
    list(pattern = "競爭者", role = "peer", lang = "zh-TW"),
    list(pattern = "(?i)\\bcompetitors?\\b", role = "peer", lang = "en"),
    list(pattern = "(?i)\\bpeers?\\b", role = "peer", lang = "en"),
    list(pattern = "(?i)\\brivals?\\b", role = "peer", lang = "en")
  )
}

.ynow_fni_lexicon_trigger_term <- function(pat) {
  t <- as.character(pat %||% "")[1]
  t <- gsub("\\\\b", "", t, perl = TRUE)
  t <- gsub("\\(\\?:[^)]*\\)", "", t, perl = TRUE)
  t <- gsub("[\\\\^$.*+?()\\[\\]{}|]", "", t, perl = TRUE)
  t <- gsub("\\s+", " ", t, perl = TRUE)
  t <- trimws(t)
  if (!nzchar(t)) t <- as.character(pat %||% "term")[1]
  substr(t, 1L, 48L)
}

.ynow_fni_lexicon_trigger_slug <- function(term) {
  t <- .ynow_fni_lexicon_trigger_term(term)
  s <- gsub("[[:space:][:punct:]]+", "_", t, perl = TRUE)
  s <- gsub("^_+|_+$", "", s, perl = TRUE)
  if (!nzchar(s)) "term" else substr(s, 1L, 48L)
}

#' Bridge triggers from earnings_call_keyword_lexicon and expand categories.
.ynow_fni_lexicon_triggers_from_ec <- function() {
  out <- list()
  seen <- character(0)
  add_one <- function(category, pattern, kind = "mention", lang = "mixed") {
    pat <- .ynow_fni_lex_chr(pattern)
    if (!nzchar(pat)) return(invisible(NULL))
    term <- .ynow_fni_lexicon_trigger_term(pat)
    slug <- .ynow_fni_lexicon_trigger_slug(term)
    key <- paste(category, slug, sep = ":")
    if (key %in% seen) return(invisible(NULL))
    seen <<- c(seen, key)
    out[[length(out) + 1L]] <<- list(
      id = paste(category, slug, sep = "_"),
      category = category,
      pattern = pat,
      term = term,
      kind = .ynow_fni_lex_chr(kind, "mention"),
      lang = lang
    )
    invisible(NULL)
  }
  lex <- NULL
  if (exists("ynow_ec_keyword_lexicon", mode = "function")) {
    lex <- tryCatch(ynow_ec_keyword_lexicon(), error = function(e) NULL)
  }
  if (is.list(lex)) {
    add_items <- function(bucket, category) {
      items <- bucket$items %||% list()
      for (it in items) {
        add_one(category, it$pat %||% it$pattern, .ynow_fni_lex_chr(it$kind, "mention"))
      }
    }
    add_items(lex$orders %||% list(), "order")
    add_items(lex$suppliers %||% list(), "supplier")
    add_items(lex$customers %||% list(), "customer")
    add_char <- function(node, category) {
      if (!is.list(node)) return(invisible(NULL))
      for (tok in c(as.character(node$zh %||% character(0)), as.character(node$en %||% character(0)))) {
        lang <- if (grepl("[A-Za-z]", tok)) "en" else "zh-TW"
        add_one(category, tok, "mention", lang)
      }
      invisible(NULL)
    }
    add_char(lex$capex, "capex")
    add_char(lex$guidance_verbs, "outlook")
    add_char(lex$inventory_pricing, "inventory")
    add_char(lex$segment_cues, "segment")
  }
  # Explicit anchors even if the EC lexicon is unavailable.
  for (t in c("指引", "展望", "guidance", "outlook", "資本支出", "CapEx")) {
    cat <- if (grepl("(?i)capex|資本支出", t, perl = TRUE)) "capex" else "outlook"
    add_one(cat, t, "mention")
  }
  out
}

.ynow_fni_lexicon_traps_from_ec <- function() {
  out <- list()
  if (!exists("ynow_ec_keyword_lexicon", mode = "function")) return(out)
  ec <- tryCatch(ynow_ec_keyword_lexicon(), error = function(e) NULL)
  traps <- if (is.list(ec)) ec$traps %||% list() else list()
  for (nm in names(traps)) {
    node <- traps[[nm]]
    if (!is.list(node)) next
    for (lang_key in c("zh", "en")) {
      pats <- as.character(node[[lang_key]] %||% character(0))
      for (pat in pats) {
        if (!nzchar(pat)) next
        out[[length(out) + 1L]] <- list(
          id = nm,
          pattern = pat,
          lang = if (identical(lang_key, "zh")) "zh-TW" else "en",
          kind = nm
        )
      }
    }
  }
  out
}

#' Resolve industry_key from an explicit key, ticker helper, or statement inference.
#' Does not invent a key and does not branch valuation formulas by ticker.
ynow_fni_resolve_industry_key <- function(industry_key = "",
                                          ticker = "",
                                          market_mode = NULL,
                                          statements = NULL) {
  key <- trimws(as.character(industry_key %||% "")[1])
  if (nzchar(key) && !is.na(key)) return(key)
  tk <- trimws(as.character(ticker %||% "")[1])
  if (nzchar(tk) && exists("resolve_industry_key_for_ticker", mode = "function")) {
    resolved <- tryCatch(
      as.character(resolve_industry_key_for_ticker(
        tk,
        market_mode = market_mode
      ) %||% "")[1],
      error = function(e) ""
    )
    if (nzchar(resolved) && !is.na(resolved)) return(resolved)
  }
  if (is.list(statements) &&
      exists("infer_industry_candidates_from_statements", mode = "function")) {
    inf <- tryCatch(
      infer_industry_candidates_from_statements(
        d_cf = statements$d_cf %||% statements$cf,
        d_is = statements$d_is %||% statements$is,
        d_bs = statements$d_bs %||% statements$bs,
        current_key = ""
      ),
      error = function(e) NULL
    )
    cands <- if (is.list(inf)) inf$candidates else NULL
    if (is.data.frame(cands) && nrow(cands) > 0 && "industry_key" %in% names(cands)) {
      top <- as.character(cands$industry_key[[1]])
      if (nzchar(top) && !is.na(top)) return(top)
    }
  }
  ""
}

#' Load 詞庫／關聯庫 (EC seed expanded into versioned packages).
ynow_fni_lexicon_load <- function(industry_key = "",
                                  ticker = "",
                                  market_mode = NULL,
                                  statements = NULL) {
  .ynow_fni_lexicon_source_packs()
  lex <- ynow_fni_lexicon_empty()
  key <- ynow_fni_resolve_industry_key(
    industry_key = industry_key,
    ticker = ticker,
    market_mode = market_mode,
    statements = statements
  )
  lex$triggers <- .ynow_fni_lexicon_triggers_from_ec()
  lex$role_cues <- .ynow_fni_lexicon_role_cue_seed()
  lex$stance <- .ynow_fni_lexicon_stance_seed()
  lex$entities <- ynow_fni_lexicon_entity_gazetteer()
  lex$industry_nouns <- ynow_fni_lexicon_industry_nouns_for(key)
  lex$associations <- ynow_fni_lexicon_association_priors()
  cal <- ynow_fni_lexicon_matrix_calibration()
  lex$assoc_matrix <- list(
    ui_hidden = TRUE,
    version = "assoc-matrix-2",
    note = "Prior weights and calibration only. Document matrix is built in F₂ and is not rendered.",
    calibration = cal
  )
  lex$traps <- .ynow_fni_lexicon_traps_from_ec()
  lex$industry_key <- key
  lex$industry_noun_pack_count <- length(ynow_fni_lexicon_industry_noun_packs())
  lex$seed_note <- "ec_keyword_bridge+gazetteer+industry_nouns+association_priors"
  if (exists("ynow_ec_keyword_lexicon", mode = "function")) {
    ec <- tryCatch(ynow_ec_keyword_lexicon(), error = function(e) NULL)
    if (is.list(ec)) lex$ec_lexicon_version <- .ynow_fni_lex_chr(ec$version, "3")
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
    industry_noun_count = length(lex$industry_nouns %||% list()),
    association_count = length(lex$associations %||% list()),
    trap_count = length(lex$traps %||% list()),
    industry_noun_pack_count = as.integer(lex$industry_noun_pack_count %||% 0L)
  )
}
