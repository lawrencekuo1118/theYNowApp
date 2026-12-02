# ==========================================
# FNI paragraph association (workflow stage F)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4.2
# Trigger arms the paragraph; the scan covers the whole paragraph:
# gazetteer entities, heuristic names (lower prior), industry nouns for
# the resolved industry_key, stance, and windowed role cues.
# Does not invent a role when cues conflict — candidates go to the matrix.

.YNOW_FNI_ASSOCIATE_VERSION <- "associate-4"

# Literal Han range so PCRE UTF-8 mode turns on even for ASCII paragraphs.
.ynow_fni_as_han_class <- function() {
  paste0(intToUtf8(0x4E00), "-", intToUtf8(0x9FFF))
}

.ynow_fni_as_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_fni_as_role_window <- function() {
  k <- 72
  if (exists("ynow_fni_lexicon_matrix_calibration", mode = "function")) {
    cal <- tryCatch(ynow_fni_lexicon_matrix_calibration(), error = function(e) NULL)
    kk <- suppressWarnings(as.numeric(cal$kappa)[1])
    if (is.finite(kk) && kk > 0) k <- kk
  } else if (exists(".YNOW_FNI_MATRIX_KAPPA", inherits = TRUE)) {
    kk <- suppressWarnings(as.numeric(get(".YNOW_FNI_MATRIX_KAPPA", inherits = TRUE))[1])
    if (is.finite(kk) && kk > 0) k <- kk
  }
  as.integer(max(24, round(2 * k)))
}

.ynow_fni_as_spans <- function(text, pattern, fixed = FALSE) {
  if (!nzchar(pattern) || !nzchar(text)) return(list())
  m <- if (isTRUE(fixed)) {
    tryCatch(gregexpr(pattern, text, fixed = TRUE), error = function(e) NULL)
  } else {
    tryCatch(
      gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE),
      error = function(e) NULL
    )
  }
  if (is.null(m) || length(m) < 1 || m[[1]][1] < 0) return(list())
  starts <- as.integer(m[[1]])
  lens <- as.integer(attr(m[[1]], "match.length"))
  lapply(seq_along(starts), function(i) {
    if (!is.finite(lens[[i]]) || lens[[i]] <= 0) return(NULL)
    list(start = starts[[i]], end = starts[[i]] + lens[[i]] - 1L)
  })
}

.ynow_fni_as_gap <- function(a0, a1, b0, b1) {
  if (!all(is.finite(c(a0, a1, b0, b1)))) return(NA_real_)
  if (a1 < b0) return(as.numeric(b0 - a1))
  if (b1 < a0) return(as.numeric(a0 - b1))
  0
}

.ynow_fni_as_overlap <- function(a0, a1, b0, b1) {
  is.finite(.ynow_fni_as_gap(a0, a1, b0, b1)) &&
    .ynow_fni_as_gap(a0, a1, b0, b1) == 0
}

.ynow_fni_as_alias_is_latin <- function(alias) {
  a <- as.character(alias %||% "")[1]
  grepl("[A-Za-z]", a) && !grepl("[^\x01-\x7F]", a)
}

.ynow_fni_as_match_triggers <- function(para_text, triggers) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  for (tr in triggers %||% list()) {
    pat <- .ynow_fni_as_chr(tr$pattern)
    if (!nzchar(pat)) next
    spans <- .ynow_fni_as_spans(txt, pat, fixed = FALSE)
    if (!length(spans)) {
      spans <- .ynow_fni_as_spans(txt, pat, fixed = TRUE)
    }
    spans <- Filter(Negate(is.null), spans)
    if (!length(spans)) next
    term <- .ynow_fni_as_chr(tr$term, pat)
    hits[[length(hits) + 1L]] <- list(
      id = .ynow_fni_as_chr(tr$id),
      category = .ynow_fni_as_chr(tr$category, "mention"),
      pattern = pat,
      term = term,
      kind = .ynow_fni_as_chr(tr$kind, "mention"),
      char_start = spans[[1]]$start,
      char_end = spans[[1]]$end,
      spans = spans
    )
  }
  hits
}

#' Cover boilerplate and the cash-flow parenthesis are not a disclosed operating line.
#' emerging growth company and 增加(減少) do not become stance.
ynow_fni_stance_span_is_false_hit <- function(text, start, end) {
  txt <- as.character(text %||% "")[1]
  n <- nchar(txt)
  if (!nzchar(txt) || n < 1L) return(FALSE)
  a <- max(1L, as.integer(start) - 48L)
  b <- min(n, as.integer(end) + 48L)
  if (!is.finite(a) || !is.finite(b) || b < a) return(FALSE)
  w <- substr(txt, a, b)
  if (grepl("emerging growth company", w, ignore.case = TRUE, perl = TRUE)) return(TRUE)
  if (grepl("增加\\s*[（(]\\s*減少\\s*[）)]", w, perl = TRUE)) return(TRUE)
  if (grepl("現金及約當現金\\s*增加", w, perl = TRUE)) return(TRUE)
  if (grepl("約當現金增加", w, perl = TRUE)) return(TRUE)
  FALSE
}

.ynow_fni_as_regex_matches <- function(text, pattern) {
  if (!nzchar(pattern) || !nzchar(text)) return(list())
  m <- tryCatch(
    gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE),
    error = function(e) NULL
  )
  if (is.null(m) || length(m) < 1 || m[[1]][1] < 0) return(list())
  starts <- as.integer(m[[1]])
  lens <- as.integer(attr(m[[1]], "match.length"))
  cap_s <- attr(m[[1]], "capture.start")
  cap_l <- attr(m[[1]], "capture.length")
  lapply(seq_along(starts), function(i) {
    if (!is.finite(lens[[i]]) || lens[[i]] <= 0) return(NULL)
    groups <- character(0)
    if (is.matrix(cap_s) && nrow(cap_s) >= i) {
      groups <- vapply(seq_len(ncol(cap_s)), function(g) {
        cs <- cap_s[i, g]
        cl <- cap_l[i, g]
        if (!is.finite(cs) || !is.finite(cl) || cs < 1 || cl <= 0) return("")
        substr(text, cs, cs + cl - 1L)
      }, character(1))
    }
    list(start = starts[[i]], end = starts[[i]] + lens[[i]] - 1L, groups = groups)
  })
}

.ynow_fni_as_situation_of_anchor <- function(label) {
  lab <- as.character(label %||% "")[1]
  if (grepl(
    "在手訂單|接單|訂單能見度|backlog|bookings|\\borders\\b",
    lab, ignore.case = TRUE, perl = TRUE
  )) return("orders")
  if (grepl("客戶|customer", lab, ignore.case = TRUE, perl = TRUE)) return("customer")
  if (grepl("供應商|供應鏈|上游|supplier|supply\\s*chain", lab, ignore.case = TRUE, perl = TRUE)) {
    return("supply_chain")
  }
  if (grepl("營運展望|展望|指引|guidance|outlook", lab, ignore.case = TRUE, perl = TRUE)) {
    return("guidance")
  }
  "performance"
}

.ynow_fni_as_situation_anchors <- function(text) {
  if (!exists("ynow_fni_stance_situation_anchor_pattern", mode = "function")) return(list())
  pat <- ynow_fni_stance_situation_anchor_pattern()
  ms <- .ynow_fni_as_regex_matches(text, pat)
  ms <- Filter(Negate(is.null), ms)
  lapply(ms, function(m) {
    label <- substr(text, m$start, m$end)
    list(
      start = m$start,
      end = m$end,
      label = label,
      situation = .ynow_fni_as_situation_of_anchor(label)
    )
  })
}

.ynow_fni_as_nearest_situation <- function(span, anchors, window = 64L) {
  if (!length(anchors)) return(NULL)
  best <- NULL
  best_gap <- Inf
  for (an in anchors) {
    gap <- .ynow_fni_as_gap(span$start, span$end, an$start, an$end)
    if (!is.finite(gap) || gap > as.numeric(window)) next
    if (gap < best_gap) {
      best_gap <- gap
      best <- an$situation
    }
  }
  best
}

#' Copy polarity from the number the materials printed. NULL = do not fire.
.ynow_fni_as_resolve_compound <- function(st, match) {
  rule <- .ynow_fni_as_chr(st$polarity_rule, "fixed")
  intens <- .ynow_fni_as_chr(st$intensity, "mid")
  if (identical(rule, "band")) return(list(polarity = "band", intensity = intens))
  if (identical(rule, "fixed")) {
    return(list(
      polarity = .ynow_fni_as_chr(st$polarity, "neutral"),
      intensity = intens
    ))
  }
  groups <- match$groups %||% character(0)
  sign <- if (length(groups) >= 1L) groups[[1]] else ""
  num_tok <- if (length(groups) >= 2L) groups[[2]] else ""
  num <- suppressWarnings(as.numeric(gsub(",", "", num_tok, fixed = TRUE)))
  if (!is.finite(num)) return(NULL)
  neg <- grepl("^[-−－(（]", sign)
  pos <- grepl("^[+＋]", sign)
  if (identical(rule, "explicit_sign")) {
    if (!neg && !pos) return(NULL)
    pol <- if (neg) "down" else "up"
  } else {
    pol <- if (neg || num < 0) "down" else if (abs(num) < 1e-9) "flat" else "up"
  }
  list(polarity = pol, intensity = intens)
}

.ynow_fni_as_stance_bucket_add <- function(bucket, term, polarity, intensity, span,
                                           channel, situation, horizon) {
  key <- paste(term, polarity, sep = "\001")
  piece <- list(start = span$start, end = span$end)
  if (!exists(key, envir = bucket, inherits = FALSE)) {
    assign(key, list(
      term = term,
      polarity = polarity,
      intensity = intensity,
      char_start = span$start,
      char_end = span$end,
      spans = list(piece),
      channel = channel,
      situation = situation,
      horizon = horizon
    ), envir = bucket)
    return(invisible(TRUE))
  }
  cur <- get(key, envir = bucket)
  cur$spans[[length(cur$spans) + 1L]] <- piece
  assign(key, cur, envir = bucket)
  invisible(TRUE)
}

.ynow_fni_as_match_stance <- function(para_text, stance) {
  txt <- as.character(para_text %||% "")[1]
  bucket <- new.env(parent = emptyenv())
  order <- character(0)
  anchors <- NULL
  for (st in stance %||% list()) {
    term <- .ynow_fni_as_chr(st$term)
    if (!nzchar(term)) next
    is_compound <- identical(.ynow_fni_as_chr(st$match, "term"), "compound") &&
      nzchar(.ynow_fni_as_chr(st$pattern))
    if (is_compound) {
      ms <- .ynow_fni_as_regex_matches(txt, .ynow_fni_as_chr(st$pattern))
      ms <- Filter(Negate(is.null), ms)
      for (m in ms) {
        if (isTRUE(ynow_fni_stance_span_is_false_hit(txt, m$start, m$end))) next
        resolved <- .ynow_fni_as_resolve_compound(st, m)
        if (is.null(resolved)) next
        key <- paste(term, resolved$polarity, sep = "\001")
        if (!key %in% order) order <- c(order, key)
        .ynow_fni_as_stance_bucket_add(
          bucket, term, resolved$polarity, resolved$intensity, m,
          channel = .ynow_fni_as_chr(st$channel, "ir_slide"),
          situation = .ynow_fni_as_chr(st$situation, "performance"),
          horizon = .ynow_fni_as_chr(st$horizon, "current")
        )
      }
      next
    }
    spans <- if (grepl("^[A-Za-z]", term)) {
      esc <- gsub("([.|()\\^{}+*?\\[\\]\\\\])", "\\\\\\1", term, perl = TRUE)
      .ynow_fni_as_spans(txt, paste0("(?<![A-Za-z0-9])", esc, "(?![A-Za-z0-9])"), fixed = FALSE)
    } else {
      .ynow_fni_as_spans(txt, term, fixed = TRUE)
    }
    spans <- Filter(Negate(is.null), spans)
    if (!length(spans)) next
    need_anchor <- if (is.null(st$require_anchor)) TRUE else isTRUE(st$require_anchor)
    window <- as.integer(st$anchor_window %||% 64L)
    if (!is.finite(window) || window < 0L) window <- 64L
    if (need_anchor && is.null(anchors)) anchors <- .ynow_fni_as_situation_anchors(txt)
    for (sp in spans) {
      if (isTRUE(ynow_fni_stance_span_is_false_hit(txt, sp$start, sp$end))) next
      situation <- .ynow_fni_as_chr(st$situation)
      if (need_anchor) {
        situation <- .ynow_fni_as_nearest_situation(sp, anchors, window)
        if (is.null(situation) || !nzchar(situation)) next
      }
      pol <- .ynow_fni_as_chr(st$polarity, "neutral")
      key <- paste(term, pol, sep = "\001")
      if (!key %in% order) order <- c(order, key)
      .ynow_fni_as_stance_bucket_add(
        bucket, term, pol, .ynow_fni_as_chr(st$intensity, "mid"), sp,
        channel = .ynow_fni_as_chr(st$channel, "spoken"),
        situation = situation,
        horizon = .ynow_fni_as_chr(st$horizon, "current")
      )
    }
  }
  lapply(order, function(key) get(key, envir = bucket, inherits = FALSE))
}

.ynow_fni_as_match_role_cues <- function(para_text, role_cues) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  for (rc in role_cues %||% list()) {
    pat <- .ynow_fni_as_chr(rc$pattern)
    if (!nzchar(pat)) next
    spans <- .ynow_fni_as_spans(txt, pat, fixed = FALSE)
    spans <- Filter(Negate(is.null), spans)
    if (!length(spans)) next
    for (sp in spans) {
      hits[[length(hits) + 1L]] <- list(
        pattern = pat,
        role = .ynow_fni_as_chr(rc$role, "unknown"),
        char_start = sp$start,
        char_end = sp$end
      )
    }
  }
  hits
}

.ynow_fni_as_match_traps <- function(para_text, traps) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  seen <- character(0)
  for (tr in traps %||% list()) {
    pat <- .ynow_fni_as_chr(tr$pattern)
    id <- .ynow_fni_as_chr(tr$id %||% tr$kind)
    if (!nzchar(pat)) next
    ok <- tryCatch(grepl(pat, txt, perl = TRUE, ignore.case = TRUE), error = function(e) FALSE)
    if (!isTRUE(ok)) next
    if (id %in% seen) next
    seen <- c(seen, id)
    hits[[length(hits) + 1L]] <- list(id = id, pattern = pat)
  }
  hits
}

.ynow_fni_as_node_id <- function(family, ...) {
  if (exists("ynow_fni_matrix_node_id", mode = "function")) {
    return(ynow_fni_matrix_node_id(family, ...))
  }
  parts <- trimws(as.character(unlist(list(...))))
  parts <- parts[nzchar(parts)]
  fam <- .ynow_fni_as_chr(family, "term")
  if (!length(parts)) return(paste0(fam, ":_"))
  slug <- gsub("\\s+", "_", paste(parts, collapse = ":"), perl = TRUE)
  paste(fam, slug, sep = ":")
}

.ynow_fni_as_occupied <- function(spans, n) {
  occ <- rep(FALSE, max(1L, n))
  for (sp in spans) {
    if (is.null(sp)) next
    a <- max(1L, as.integer(sp$start))
    b <- min(n, as.integer(sp$end))
    if (is.finite(a) && is.finite(b) && b >= a) occ[a:b] <- TRUE
  }
  occ
}

.ynow_fni_as_span_free <- function(occ, start, end) {
  n <- length(occ)
  a <- max(1L, as.integer(start))
  b <- min(n, as.integer(end))
  if (!is.finite(a) || !is.finite(b) || b < a || a > n) return(FALSE)
  !any(occ[a:b])
}

#' Gazetteer hits. Longest alias wins; overlapping spans collapse to one entity.
.ynow_fni_as_gazetteer_entities <- function(para_text, entities) {
  txt <- as.character(para_text %||% "")[1]
  n <- nchar(txt)
  if (!n || !length(entities)) return(list())
  raw <- list()
  for (ent in entities) {
    aliases <- as.character(ent$aliases %||% ent$canonical %||% character(0))
    aliases <- unique(aliases[nzchar(aliases)])
    aliases <- aliases[order(nchar(aliases), decreasing = TRUE)]
    for (al in aliases) {
      if (.ynow_fni_as_alias_is_latin(al)) {
        if (nchar(al) < 3L) next
        esc <- gsub("([.|()\\^{}+*?\\[\\]\\\\])", "\\\\\\1", al, perl = TRUE)
        spans <- .ynow_fni_as_spans(
          txt,
          paste0("(?<![A-Za-z0-9])", esc, "(?![A-Za-z0-9])"),
          fixed = FALSE
        )
      } else {
        spans <- .ynow_fni_as_spans(txt, al, fixed = TRUE)
      }
      for (sp in spans) {
        if (is.null(sp)) next
        raw[[length(raw) + 1L]] <- list(
          ent = ent,
          start = sp$start,
          end = sp$end,
          span_n = sp$end - sp$start + 1L
        )
      }
    }
  }
  if (!length(raw)) return(list())
  ord <- order(vapply(raw, function(h) h$span_n, numeric(1)), decreasing = TRUE)
  raw <- raw[ord]
  occ <- rep(FALSE, n)
  kept <- list()
  for (h in raw) {
    if (!.ynow_fni_as_span_free(occ, h$start, h$end)) next
    occ[max(1L, h$start):min(n, h$end)] <- TRUE
    kept[[length(kept) + 1L]] <- h
  }
  by_id <- list()
  for (h in kept) {
    id <- .ynow_fni_as_chr(h$ent$entity_id)
    if (!nzchar(id)) next
    if (is.null(by_id[[id]])) {
      by_id[[id]] <- list(ent = h$ent, spans = list())
    }
    by_id[[id]]$spans[[length(by_id[[id]]$spans) + 1L]] <- list(start = h$start, end = h$end)
  }
  lapply(by_id, function(g) {
    spans <- g$spans
    .ynow_fni_as_entity_record(
      name = .ynow_fni_as_chr(g$ent$canonical),
      entity_id = .ynow_fni_as_chr(g$ent$entity_id),
      market = .ynow_fni_as_chr(g$ent$market),
      source = "gazetteer",
      default_role = .ynow_fni_as_chr(g$ent$default_role),
      spans = spans
    )
  })
}

.ynow_fni_as_entity_record <- function(name, entity_id, market, source, default_role, spans) {
  spans <- Filter(Negate(is.null), spans)
  start <- if (length(spans)) min(vapply(spans, function(s) s$start, numeric(1))) else NA_integer_
  end <- if (length(spans)) max(vapply(spans, function(s) s$end, numeric(1))) else NA_integer_
  node <- if (identical(source, "gazetteer")) {
    .ynow_fni_as_node_id("entity", market, name)
  } else {
    .ynow_fni_as_node_id("entity", "heur", name)
  }
  list(
    name = name,
    entity_id = if (nzchar(entity_id)) entity_id else paste0("heur:", name),
    node_id = node,
    market = market,
    source = source,
    default_role = default_role,
    role_hint = "unknown",
    role_candidates = list(),
    cue = source,
    char_start = start,
    char_end = end,
    char_offsets = spans
  )
}

.ynow_fni_as_heuristic_entities <- function(para_text, occupied_spans) {
  txt <- as.character(para_text %||% "")[1]
  n <- nchar(txt)
  occ <- .ynow_fni_as_occupied(occupied_spans, n)
  out <- list()
  add_span <- function(name, start, end, cue) {
    if (!nzchar(name)) return(invisible(NULL))
    if (!.ynow_fni_as_span_free(occ, start, end)) return(invisible(NULL))
    occ[max(1L, start):min(n, end)] <<- TRUE
    out[[length(out) + 1L]] <<- .ynow_fni_as_entity_record(
      name = name,
      entity_id = paste0("heur:", name),
      market = "heur",
      source = "heuristic",
      default_role = "",
      spans = list(list(start = start, end = end))
    )
    invisible(NULL)
  }
  zh <- gregexpr(
    paste0("[", .ynow_fni_as_han_class(), "]{2,12}(?:股份有限公司|有限公司|公司|集團)"),
    txt,
    perl = TRUE
  )
  if (zh[[1]][1] > 0) {
    starts <- as.integer(zh[[1]])
    lens <- as.integer(attr(zh[[1]], "match.length"))
    names_zh <- regmatches(txt, zh)[[1]]
    stop_zh <- c("本公司", "貴公司", "該公司", "子公司")
    for (i in seq_along(names_zh)) {
      if (names_zh[[i]] %in% stop_zh) next
      add_span(names_zh[[i]], starts[[i]], starts[[i]] + lens[[i]] - 1L, "heuristic_cjk")
    }
  }
  en <- gregexpr(
    "\\b[A-Z][A-Za-z0-9&.'\\-]{1,40}(?:\\s+[A-Z][A-Za-z0-9&.'\\-]{1,40}){0,3}\\s+(?:Inc\\.?|Corp\\.?|Corporation|Company|Co\\.?|Ltd\\.?|LLC)\\b",
    txt,
    perl = TRUE
  )
  if (en[[1]][1] > 0) {
    starts <- as.integer(en[[1]])
    lens <- as.integer(attr(en[[1]], "match.length"))
    names_en <- regmatches(txt, en)[[1]]
    for (i in seq_along(names_en)) {
      add_span(names_en[[i]], starts[[i]], starts[[i]] + lens[[i]] - 1L, "heuristic_en")
    }
  }
  # Cap heuristic harvest; gazetteer is the higher prior.
  utils::head(out, 6L)
}

.ynow_fni_as_industry_hits <- function(para_text, nouns) {
  txt <- as.character(para_text %||% "")[1]
  hits <- list()
  seen <- character(0)
  for (n in nouns %||% list()) {
    term <- .ynow_fni_as_chr(n$term)
    key <- .ynow_fni_as_chr(n$industry_key)
    aliases <- unique(c(term, as.character(n$aliases %||% character(0))))
    aliases <- aliases[nzchar(aliases)]
    aliases <- aliases[order(nchar(aliases), decreasing = TRUE)]
    found <- NULL
    for (al in aliases) {
      spans <- if (.ynow_fni_as_alias_is_latin(al)) {
        if (nchar(al) < 2L) next
        esc <- gsub("([.|()\\^{}+*?\\[\\]\\\\])", "\\\\\\1", al, perl = TRUE)
        .ynow_fni_as_spans(txt, paste0("(?<![A-Za-z0-9])", esc, "(?![A-Za-z0-9])"), fixed = FALSE)
      } else {
        .ynow_fni_as_spans(txt, al, fixed = TRUE)
      }
      spans <- Filter(Negate(is.null), spans)
      if (length(spans)) {
        found <- spans
        break
      }
    }
    if (is.null(found)) next
    nid <- .ynow_fni_as_node_id("industry", key, term)
    if (nid %in% seen) next
    seen <- c(seen, nid)
    hits[[length(hits) + 1L]] <- list(
      term = term,
      industry_key = key,
      node_id = nid,
      source = "industry",
      char_start = found[[1]]$start,
      char_end = found[[1]]$end,
      char_offsets = found
    )
  }
  hits
}

.ynow_fni_as_min_gap_to_spans <- function(start, end, spans) {
  if (!length(spans)) return(NA_real_)
  gaps <- vapply(spans, function(sp) {
    .ynow_fni_as_gap(start, end, sp$start, sp$end)
  }, numeric(1))
  gaps <- gaps[is.finite(gaps)]
  if (!length(gaps)) NA_real_ else min(gaps)
}

.ynow_fni_as_role_candidates <- function(entity, role_cues, associations, trigger_cats) {
  window <- .ynow_fni_as_role_window()
  spans <- entity$char_offsets %||% list()
  bucket <- list()
  touch <- function(role, origin, dist, association_weight = NA_real_) {
    role <- .ynow_fni_as_chr(role, "unknown")
    if (!nzchar(role)) return(invisible(NULL))
    cur <- bucket[[role]]
    if (is.null(cur)) {
      cur <- list(
        role = role,
        origins = character(0),
        dist = NA_real_,
        association_weight = NA_real_,
        has_role_cue = FALSE
      )
    }
    cur$origins <- unique(c(cur$origins, origin))
    if (identical(origin, "role_cue")) cur$has_role_cue <- TRUE
    if (is.finite(dist) && (!is.finite(cur$dist) || dist < cur$dist)) cur$dist <- dist
    aw <- suppressWarnings(as.numeric(association_weight)[1])
    if (is.finite(aw) && (!is.finite(cur$association_weight) || aw > cur$association_weight)) {
      cur$association_weight <- aw
    }
    bucket[[role]] <<- cur
    invisible(NULL)
  }
  for (cue in role_cues %||% list()) {
    dist <- .ynow_fni_as_min_gap_to_spans(cue$char_start, cue$char_end, spans)
    if (!is.finite(dist) || dist > window) next
    touch(cue$role, "role_cue", dist)
  }
  ent_id <- .ynow_fni_as_chr(entity$entity_id)
  cats <- as.character(trigger_cats %||% character(0))
  for (a in associations %||% list()) {
    if (!identical(.ynow_fni_as_chr(a$entity_id), ent_id)) next
    cat <- .ynow_fni_as_chr(a$trigger_category)
    if (nzchar(cat) && length(cats) && !(cat %in% cats) && !identical(cat, "*")) next
    touch(
      .ynow_fni_as_chr(a$preferred_role, "unknown"),
      "association",
      0,
      a$weight
    )
  }
  dr <- .ynow_fni_as_chr(entity$default_role)
  if (nzchar(dr) && !identical(dr, "unknown")) touch(dr, "default_role", 0)
  if (!length(bucket)) {
    touch("unknown", "unknown", NA_real_)
  }
  unname(lapply(bucket, function(c) {
    origin <- if ("role_cue" %in% c$origins && is.finite(c$association_weight)) {
      "association"
    } else if ("role_cue" %in% c$origins) {
      "role_cue"
    } else if ("association" %in% c$origins) {
      "association"
    } else if ("default_role" %in% c$origins) {
      "default_role"
    } else {
      "unknown"
    }
    list(
      role = c$role,
      origin = origin,
      dist = c$dist,
      association_weight = c$association_weight,
      has_role_cue = isTRUE(c$has_role_cue)
    )
  }))
}

.ynow_fni_as_provisional_role <- function(candidates) {
  cues <- Filter(function(c) isTRUE(c$has_role_cue), candidates %||% list())
  cue_roles <- unique(vapply(cues, function(c) c$role, character(1)))
  cue_roles <- cue_roles[nzchar(cue_roles) & cue_roles != "unknown"]
  if (length(cue_roles) == 1L) return(cue_roles[[1]])
  if (length(cue_roles) > 1L) return("unknown")
  assoc <- Filter(function(c) identical(c$origin, "association") && !identical(c$role, "unknown"), candidates)
  if (length(assoc) == 1L) return(assoc[[1]]$role)
  defs <- Filter(function(c) identical(c$origin, "default_role"), candidates)
  if (length(defs) == 1L) return(defs[[1]]$role)
  "unknown"
}

.ynow_fni_as_amount <- function(para_text) {
  txt <- as.character(para_text %||% "")[1]
  pats <- c(
    "(?:NT\\$|USD|US\\$|新台幣)\\s*[0-9]+(?:\\.[0-9]+)?\\s*(?:億|萬|million|billion|bn|mn)?",
    "[0-9]+(?:\\.[0-9]+)?\\s*(?:億元|萬元|百萬美元|億美元)"
  )
  for (p in pats) {
    m <- tryCatch(regexpr(p, txt, perl = TRUE, ignore.case = TRUE), error = function(e) -1L)
    if (is.numeric(m) && m[[1]] > 0) {
      hit <- regmatches(txt, m)
      if (length(hit) && nzchar(hit[[1]])) return(hit[[1]])
    }
  }
  NA_character_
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
      term_ids = character(0),
      amount = NA_character_,
      status = "no_trigger"
    ))
  }
  stance <- .ynow_fni_as_match_stance(text, lexicon$stance %||% list())
  role_cues <- .ynow_fni_as_match_role_cues(text, lexicon$role_cues %||% list())
  traps <- .ynow_fni_as_match_traps(text, lexicon$traps %||% list())
  entities <- .ynow_fni_as_gazetteer_entities(text, lexicon$entities %||% list())
  gz_spans <- unlist(lapply(entities, function(e) e$char_offsets), recursive = FALSE)
  heur <- .ynow_fni_as_heuristic_entities(text, gz_spans)
  entities <- c(entities, heur)
  cats <- unique(vapply(triggers, function(t) t$category, character(1)))
  entities <- lapply(entities, function(e) {
    e$role_candidates <- .ynow_fni_as_role_candidates(
      e,
      role_cues,
      lexicon$associations %||% list(),
      cats
    )
    e$role_hint <- .ynow_fni_as_provisional_role(e$role_candidates)
    if (!identical(e$role_hint, "unknown")) {
      e$cue <- paste(e$cue %||% e$source, e$role_hint, sep = "|")
    }
    e
  })
  industry_hits <- .ynow_fni_as_industry_hits(text, lexicon$industry_nouns %||% list())
  quote <- text
  if (nchar(quote) > 420L) quote <- substr(quote, 1L, 420L)
  term_ids <- c(
    vapply(triggers, function(t) {
      .ynow_fni_as_node_id("trigger", t$category, t$term)
    }, character(1)),
    vapply(triggers, function(t) .ynow_fni_as_node_id("category", t$category), character(1)),
    vapply(entities, function(e) .ynow_fni_as_chr(e$node_id), character(1)),
    vapply(industry_hits, function(h) .ynow_fni_as_chr(h$node_id), character(1)),
    vapply(stance, function(s) .ynow_fni_as_node_id("stance", s$polarity, s$term), character(1))
  )
  term_ids <- unique(term_ids[nzchar(term_ids)])
  list(
    para_id = .ynow_fni_as_chr(para$para_id),
    section_hint = .ynow_fni_as_chr(para$section_hint, "unknown"),
    triggers = triggers,
    entities = entities,
    industry_hits = industry_hits,
    stance = stance,
    role_cues = role_cues,
    traps = traps,
    evidence_quote = quote,
    categories = cats,
    term_ids = term_ids,
    amount = .ynow_fni_as_amount(text),
    status = "ok"
  )
}

#' Stage F — run association over all paragraphs.
ynow_fni_stage_associate <- function(paragraphs, lexicon = NULL) {
  if (is.null(lexicon)) {
    lexicon <- if (exists("ynow_fni_lexicon_load", mode = "function")) {
      ynow_fni_lexicon_load()
    } else {
      list(triggers = list(), stance = list(), role_cues = list(), entities = list())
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
    industry_key = .ynow_fni_as_chr(lexicon$industry_key),
    meta = list(
      paragraph_count = length(paras),
      trigger_armed = length(active)
    )
  )
}
