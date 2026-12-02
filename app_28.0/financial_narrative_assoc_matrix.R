# ==========================================
# FNI vocabulary association matrix + probability compare (internal)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4.4
# Product logic includes the FULL matrix and probability comparisons.
# UI must NOT render the matrix — qualitative outcomes only.
# Priors come from the lexicon packages. τ / δ / κ are fixed engineering
# heuristics (not ML-trained). The matrix and probability compares stay
# engine-internal — never a UI panel. Optional dump: YNOW_FNI_EXPORT_MATRIX=1.

.YNOW_FNI_ASSOC_MATRIX_VERSION <- "assoc-matrix-2"

.ynow_fni_mx_calibration <- function() {
  if (exists("ynow_fni_lexicon_matrix_calibration", mode = "function")) {
    cal <- tryCatch(ynow_fni_lexicon_matrix_calibration(), error = function(e) NULL)
    if (is.list(cal) && is.finite(suppressWarnings(as.numeric(cal$tau)[1]))) return(cal)
  }
  list(tau = 0.80, delta = 0.18, kappa = 72, support_floor = 0.20, kind_weights = list())
}

# Engineering defaults (not academic standards), aligned with lexicon calibration.
.YNOW_FNI_MATRIX_TAU <- .ynow_fni_mx_calibration()$tau
.YNOW_FNI_MATRIX_DELTA <- .ynow_fni_mx_calibration()$delta
.YNOW_FNI_MATRIX_KAPPA <- .ynow_fni_mx_calibration()$kappa
.YNOW_FNI_MATRIX_SUPPORT_FLOOR <- .ynow_fni_mx_calibration()$support_floor

.ynow_fni_mx_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

.ynow_fni_mx_num <- function(x, default = NA_real_) {
  v <- suppressWarnings(as.numeric(x)[1])
  if (!is.finite(v)) default else v
}

#' Empty sparse association matrix shell.
ynow_fni_assoc_matrix_empty <- function(doc_id = "", period = "") {
  list(
    version = .YNOW_FNI_ASSOC_MATRIX_VERSION,
    doc_id = .ynow_fni_mx_chr(doc_id),
    period = .ynow_fni_mx_chr(period),
    nodes = list(),
    edges = list(),
    compares = list(),
    meta = list(
      ui_hidden = TRUE,
      note = "Full vocabulary association matrix — engine-internal; not for UI render."
    )
  )
}

#' Mint a stable vocabulary node id.
ynow_fni_matrix_node_id <- function(family, ...) {
  parts <- trimws(as.character(unlist(list(...))))
  parts <- parts[nzchar(parts)]
  fam <- .ynow_fni_mx_chr(family, "term")
  if (!length(parts)) return(paste0(fam, ":_"))
  # Collapse whitespace; keep readable ids.
  slug <- gsub("\\s+", "_", paste(parts, collapse = ":"), perl = TRUE)
  paste(fam, slug, sep = ":")
}

#' Ensure node exists on matrix; return id.
ynow_fni_matrix_upsert_node <- function(matrix, id, family, label = "", meta = list()) {
  id <- .ynow_fni_mx_chr(id)
  if (!nzchar(id)) return(matrix)
  if (is.null(matrix$nodes)) matrix$nodes <- list()
  if (is.null(matrix$nodes[[id]])) {
    matrix$nodes[[id]] <- list(
      id = id,
      family = .ynow_fni_mx_chr(family, "term"),
      label = .ynow_fni_mx_chr(label, id),
      meta = meta
    )
  }
  matrix
}

.ynow_fni_mx_edge_key <- function(i, j, edge_type) {
  paste(i, j, edge_type, sep = "|")
}

#' Upsert / accumulate a sparse edge.
ynow_fni_matrix_add_edge <- function(matrix,
                                     i,
                                     j,
                                     edge_type = "cooccur",
                                     count = 1,
                                     weight_lexicon = 1,
                                     weight_distance = 1,
                                     para_id = "",
                                     period = "") {
  i <- .ynow_fni_mx_chr(i)
  j <- .ynow_fni_mx_chr(j)
  if (!nzchar(i) || !nzchar(j)) return(matrix)
  et <- .ynow_fni_mx_chr(edge_type, "cooccur")
  key <- .ynow_fni_mx_edge_key(i, j, et)
  if (is.null(matrix$edges)) matrix$edges <- list()
  cur <- matrix$edges[[key]]
  if (is.null(cur)) {
    cur <- list(
      i = i,
      j = j,
      edge_type = et,
      count = 0,
      weight_lexicon = .ynow_fni_mx_num(weight_lexicon, 1),
      weight_distance = .ynow_fni_mx_num(weight_distance, 1),
      score_raw = NA_real_,
      p = NA_real_,
      support_para_ids = character(0),
      period = .ynow_fni_mx_chr(period)
    )
  }
  cur$count <- as.numeric(cur$count %||% 0) + .ynow_fni_mx_num(count, 1)
  # Keep the stronger lexicon prior; average distance decay across supports.
  cur$weight_lexicon <- max(
    .ynow_fni_mx_num(cur$weight_lexicon, 1),
    .ynow_fni_mx_num(weight_lexicon, 1)
  )
  d_add <- .ynow_fni_mx_num(weight_distance, 0)
  if (!is.finite(d_add) || d_add < 0) d_add <- 0
  cur$weight_distance_sum <- .ynow_fni_mx_num(cur$weight_distance_sum, 0) + d_add
  cur$weight_distance <- if (cur$count > 0) cur$weight_distance_sum / cur$count else d_add
  pid <- .ynow_fni_mx_chr(para_id)
  if (nzchar(pid)) {
    cur$support_para_ids <- unique(c(as.character(cur$support_para_ids %||% character(0)), pid))
  }
  matrix$edges[[key]] <- cur
  matrix
}

.ynow_fni_mx_kind_weight <- function(kw, name, default) {
  v <- suppressWarnings(as.numeric(kw[[name]] %||% default)[1])
  if (!is.finite(v) || v < 0) default else v
}

#' Lexicon prior for one edge.
#' Explicit associations[] weight wins over kind defaults.
#' Else gazetteer > industry noun > heuristic name.
ynow_fni_matrix_lexicon_prior <- function(edge_type,
                                          entity_source = "",
                                          trigger_kind = "mention",
                                          has_role_cue = FALSE,
                                          association_weight = NA_real_,
                                          prior_mode = "kind_default",
                                          lexicon = NULL) {
  cal <- NULL
  if (is.list(lexicon) && is.list(lexicon$assoc_matrix$calibration)) {
    cal <- lexicon$assoc_matrix$calibration
  }
  if (!is.list(cal)) cal <- .ynow_fni_mx_calibration()
  kw <- cal$kind_weights %||% list()
  src <- .ynow_fni_mx_chr(entity_source)
  src_m <- if (identical(src, "gazetteer")) {
    .ynow_fni_mx_kind_weight(kw, "gazetteer", 1.40)
  } else if (identical(src, "industry")) {
    .ynow_fni_mx_kind_weight(kw, "industry", 1.22)
  } else if (identical(src, "heuristic")) {
    .ynow_fni_mx_kind_weight(kw, "heuristic", 0.62)
  } else {
    1
  }
  kind_m <- if (identical(.ynow_fni_mx_chr(trigger_kind), "constraint")) {
    .ynow_fni_mx_kind_weight(kw, "constraint", 0.86)
  } else {
    .ynow_fni_mx_kind_weight(kw, "mention", 1)
  }
  et <- .ynow_fni_mx_chr(edge_type, "cooccur")
  mode <- .ynow_fni_mx_chr(prior_mode, "kind_default")
  aw <- suppressWarnings(as.numeric(association_weight)[1])
  if (identical(mode, "unknown")) {
    return(.ynow_fni_mx_kind_weight(kw, "unknown_role", 0.22))
  }
  if (identical(mode, "association") && is.finite(aw) && aw > 0) {
    w <- aw * kind_m
    if (isTRUE(has_role_cue) && identical(et, "role_link")) {
      w <- w * .ynow_fni_mx_kind_weight(kw, "role_cue", 1.50)
    }
    return(w)
  }
  if (identical(mode, "role_cue")) {
    return(
      .ynow_fni_mx_kind_weight(kw, "role_link", 1.18) *
        src_m * kind_m * .ynow_fni_mx_kind_weight(kw, "role_cue", 1.50)
    )
  }
  if (identical(mode, "default_role")) {
    return(
      .ynow_fni_mx_kind_weight(kw, "role_link", 1.18) *
        src_m * kind_m * .ynow_fni_mx_kind_weight(kw, "default_role", 0.80)
    )
  }
  base_name <- switch(
    et,
    prior = "prior",
    role_link = "role_link",
    stance_link = "stance_link",
    industry_link = "industry_link",
    "cooccur"
  )
  base <- .ynow_fni_mx_kind_weight(kw, base_name, 1) * src_m * kind_m
  if (is.finite(aw) && aw > 0 && et %in% c("cooccur", "prior", "role_link")) {
    base <- max(base, aw)
  }
  if (isTRUE(has_role_cue) && identical(et, "cooccur")) base <- base * 1.08
  base
}

.ynow_fni_mx_span_gap <- function(a0, a1, b0, b1) {
  if (exists(".ynow_fni_as_gap", mode = "function")) {
    return(.ynow_fni_as_gap(a0, a1, b0, b1))
  }
  if (!all(is.finite(c(a0, a1, b0, b1)))) return(NA_real_)
  if (a1 < b0) return(as.numeric(b0 - a1))
  if (b1 < a0) return(as.numeric(a0 - b1))
  0
}

.ynow_fni_mx_min_gap <- function(spans_a, spans_b) {
  if (!length(spans_a) || !length(spans_b)) return(NA_real_)
  best <- NA_real_
  for (a in spans_a) {
    for (b in spans_b) {
      g <- .ynow_fni_mx_span_gap(a$start %||% a$char_start, a$end %||% a$char_end,
                                 b$start %||% b$char_start, b$end %||% b$char_end)
      if (is.finite(g) && (!is.finite(best) || g < best)) best <- g
    }
  }
  best
}

.ynow_fni_mx_lookup_association <- function(lexicon, entity_id, categories) {
  best <- NA_real_
  role <- ""
  ent <- .ynow_fni_mx_chr(entity_id)
  cats <- as.character(categories %||% character(0))
  for (a in lexicon$associations %||% list()) {
    if (!identical(.ynow_fni_mx_chr(a$entity_id), ent)) next
    cat <- .ynow_fni_mx_chr(a$trigger_category)
    if (nzchar(cat) && length(cats) && !(cat %in% cats)) next
    w <- .ynow_fni_mx_num(a$weight, NA_real_)
    if (is.finite(w) && (!is.finite(best) || w > best)) {
      best <- w
      role <- .ynow_fni_mx_chr(a$preferred_role)
    }
  }
  list(weight = best, role = role)
}

#' Distance decay inside a paragraph.
ynow_fni_matrix_distance_weight <- function(dist_chars, kappa = NULL) {
  k <- .ynow_fni_mx_num(kappa, .YNOW_FNI_MATRIX_KAPPA)
  if (!is.finite(k) || k <= 0) k <- .YNOW_FNI_MATRIX_KAPPA
  d <- .ynow_fni_mx_num(dist_chars, 0)
  if (!is.finite(d) || d < 0) d <- 0
  1 / (1 + d / k)
}

#' Raw score: lexicon × log(1+count) × distance (evidence required upstream).
ynow_fni_matrix_raw_score <- function(weight_lexicon, count, weight_distance) {
  w <- .ynow_fni_mx_num(weight_lexicon, 0)
  c <- max(0, .ynow_fni_mx_num(count, 0))
  d <- max(0, .ynow_fni_mx_num(weight_distance, 0))
  w * log1p(c) * d
}

#' Softmax probabilities over a competing candidate set.
ynow_fni_matrix_softmax <- function(scores, tau = NULL) {
  tau <- .ynow_fni_mx_num(tau, .YNOW_FNI_MATRIX_TAU)
  if (!is.finite(tau) || tau <= 0) tau <- .YNOW_FNI_MATRIX_TAU
  s <- as.numeric(scores)
  if (!length(s)) return(numeric(0))
  s[!is.finite(s)] <- -Inf
  if (all(!is.finite(s))) return(rep(NA_real_, length(s)))
  z <- s / tau
  z <- z - max(z[is.finite(z)])
  e <- exp(z)
  e[!is.finite(e)] <- 0
  den <- sum(e)
  if (!is.finite(den) || den <= 0) return(rep(NA_real_, length(s)))
  e / den
}

#' Compare competing associations; abstain when margin < delta.
ynow_fni_matrix_compare <- function(candidates,
                                    compare_key = "",
                                    delta = NULL,
                                    support_floor = NULL) {
  delta <- .ynow_fni_mx_num(delta, .YNOW_FNI_MATRIX_DELTA)
  floor <- .ynow_fni_mx_num(support_floor, .YNOW_FNI_MATRIX_SUPPORT_FLOOR)
  cands <- candidates %||% list()
  if (!length(cands)) {
    return(list(
      compare_key = .ynow_fni_mx_chr(compare_key),
      candidates = list(),
      winner = "",
      margin = NA_real_,
      abstain = TRUE,
      reason = "empty_set"
    ))
  }
  scores <- vapply(cands, function(c) .ynow_fni_mx_num(c$score_raw, -Inf), numeric(1))
  # Singleton: p = 1 only when raw score clears the support floor; else abstain.
  if (length(cands) == 1L) {
    s1 <- scores[[1]]
    ok <- is.finite(s1) && s1 >= floor
    cands[[1]]$p <- if (ok) 1 else NA_real_
    return(list(
      compare_key = .ynow_fni_mx_chr(compare_key),
      candidates = cands,
      winner = if (ok) .ynow_fni_mx_chr(cands[[1]]$label %||% cands[[1]]$id %||% cands[[1]]$role_or_polarity) else "",
      winner_id = if (ok) .ynow_fni_mx_chr(cands[[1]]$id) else "",
      margin = if (ok) 1 else NA_real_,
      abstain = !ok,
      reason = if (ok) "ok" else "below_support_floor"
    ))
  }
  probs <- ynow_fni_matrix_softmax(scores)
  for (i in seq_along(cands)) {
    cands[[i]]$p <- probs[[i]]
  }
  ord <- order(probs, decreasing = TRUE, na.last = TRUE)
  best <- cands[[ord[[1]]]]
  p1 <- .ynow_fni_mx_num(best$p, 0)
  p2 <- .ynow_fni_mx_num(cands[[ord[[2]]]]$p, 0)
  margin <- p1 - p2
  best_s <- .ynow_fni_mx_num(best$score_raw, -Inf)
  abstain <- !is.finite(p1) || !is.finite(margin) || isTRUE(margin < delta) || !is.finite(best_s) || isTRUE(best_s < floor)
  list(
    compare_key = .ynow_fni_mx_chr(compare_key),
    candidates = cands,
    winner = if (isTRUE(abstain)) "" else .ynow_fni_mx_chr(best$label %||% best$id %||% best$role_or_polarity),
    winner_id = if (isTRUE(abstain)) "" else .ynow_fni_mx_chr(best$id),
    margin = margin,
    abstain = abstain,
    reason = if (isTRUE(abstain)) {
      if (!is.finite(best_s) || isTRUE(best_s < floor)) "below_support_floor" else "margin_too_small"
    } else {
      "ok"
    }
  )
}

#' Build nodes/edges from paragraph association rows (stage F₂ build).
ynow_fni_stage_matrix_build <- function(associate_result,
                                        period = "",
                                        doc_id = "",
                                        lexicon = NULL) {
  mx <- ynow_fni_assoc_matrix_empty(doc_id = doc_id, period = period)
  if (!is.list(lexicon) && exists("ynow_fni_lexicon_load", mode = "function")) {
    lexicon <- tryCatch(ynow_fni_lexicon_load(), error = function(e) list())
  }
  rows <- if (is.list(associate_result)) associate_result$rows %||% list() else list()
  for (row in rows) {
    if (!identical(row$status %||% "", "ok")) next
    if (!nzchar(.ynow_fni_mx_chr(row$evidence_quote))) next
    pid <- .ynow_fni_mx_chr(row$para_id)
    cats <- as.character(row$categories %||% character(0))
    trig_ids <- character(0)
    trig_spans <- list()
    for (tr in row$triggers %||% list()) {
      term <- .ynow_fni_mx_chr(tr$term, .ynow_fni_mx_chr(tr$pattern))
      tid <- ynow_fni_matrix_node_id(
        "trigger",
        .ynow_fni_mx_chr(tr$category, "mention"),
        term
      )
      mx <- ynow_fni_matrix_upsert_node(
        mx, tid, "trigger",
        label = term,
        meta = list(category = tr$category, kind = tr$kind %||% "mention")
      )
      trig_ids <- c(trig_ids, tid)
      spans <- tr$spans %||% list(list(start = tr$char_start, end = tr$char_end))
      trig_spans[[tid]] <- spans
      cat_id <- ynow_fni_matrix_node_id("category", .ynow_fni_mx_chr(tr$category, "mention"))
      mx <- ynow_fni_matrix_upsert_node(mx, cat_id, "category", label = tr$category)
      mx <- ynow_fni_matrix_add_edge(
        mx, tid, cat_id,
        edge_type = "prior",
        weight_lexicon = ynow_fni_matrix_lexicon_prior(
          "prior",
          trigger_kind = tr$kind %||% "mention",
          lexicon = lexicon
        ),
        weight_distance = 1,
        para_id = pid,
        period = period
      )
    }
    for (st in row$stance %||% list()) {
      sid <- ynow_fni_matrix_node_id(
        "stance",
        .ynow_fni_mx_chr(st$polarity, "neutral"),
        .ynow_fni_mx_chr(st$term)
      )
      mx <- ynow_fni_matrix_upsert_node(
        mx, sid, "stance",
        label = .ynow_fni_mx_chr(st$term),
        meta = list(
          polarity = st$polarity,
          intensity = st$intensity,
          situation = st$situation %||% "",
          channel = st$channel %||% "",
          horizon = st$horizon %||% ""
        )
      )
      st_spans <- st$spans %||% list(list(start = st$char_start, end = st$char_end))
      for (tid in trig_ids) {
        gap <- .ynow_fni_mx_min_gap(trig_spans[[tid]], st_spans)
        dwt <- if (is.finite(gap)) ynow_fni_matrix_distance_weight(gap) else 0.85
        mx <- ynow_fni_matrix_add_edge(
          mx, tid, sid,
          edge_type = "stance_link",
          weight_lexicon = ynow_fni_matrix_lexicon_prior(
            "stance_link",
            lexicon = lexicon
          ),
          weight_distance = dwt,
          para_id = pid,
          period = period
        )
      }
    }
    for (ent in row$entities %||% list()) {
      src <- .ynow_fni_mx_chr(ent$source, "heuristic")
      market <- if (identical(src, "gazetteer")) {
        .ynow_fni_mx_chr(ent$market, "tw")
      } else {
        "heur"
      }
      eid <- .ynow_fni_mx_chr(ent$node_id)
      if (!nzchar(eid)) {
        eid <- ynow_fni_matrix_node_id("entity", market, .ynow_fni_mx_chr(ent$name))
      }
      mx <- ynow_fni_matrix_upsert_node(
        mx, eid, "entity",
        label = .ynow_fni_mx_chr(ent$name),
        meta = list(source = src, role_hint = ent$role_hint, entity_id = ent$entity_id)
      )
      ent_spans <- ent$char_offsets %||% list(list(start = ent$char_start, end = ent$char_end))
      cands <- ent$role_candidates %||% list()
      if (!length(cands)) {
        cands <- list(list(
          role = .ynow_fni_mx_chr(ent$role_hint, "unknown"),
          origin = "unknown",
          has_role_cue = FALSE,
          association_weight = NA_real_,
          dist = NA_real_
        ))
      }
      assoc_hit <- .ynow_fni_mx_lookup_association(lexicon, ent$entity_id, cats)
      for (cand in cands) {
        role <- .ynow_fni_mx_chr(cand$role, "unknown")
        rid <- ynow_fni_matrix_node_id("role", role)
        mx <- ynow_fni_matrix_upsert_node(mx, rid, "role", label = role)
        mode <- .ynow_fni_mx_chr(cand$origin, "unknown")
        aw <- cand$association_weight
        if (!is.finite(.ynow_fni_mx_num(aw, NA_real_)) &&
            identical(role, assoc_hit$role) && is.finite(assoc_hit$weight)) {
          aw <- assoc_hit$weight
          if (identical(mode, "unknown") || identical(mode, "kind_default")) mode <- "association"
        }
        d_chars <- .ynow_fni_mx_num(cand$dist, NA_real_)
        dwt <- if (is.finite(d_chars)) ynow_fni_matrix_distance_weight(d_chars) else 1
        w <- ynow_fni_matrix_lexicon_prior(
          "role_link",
          entity_source = src,
          trigger_kind = "mention",
          has_role_cue = isTRUE(cand$has_role_cue),
          association_weight = aw,
          prior_mode = mode,
          lexicon = lexicon
        )
        mx <- ynow_fni_matrix_add_edge(
          mx, eid, rid,
          edge_type = "role_link",
          weight_lexicon = w,
          weight_distance = dwt,
          para_id = pid,
          period = period
        )
      }
      for (i in seq_along(trig_ids)) {
        tid <- trig_ids[[i]]
        tr <- row$triggers[[i]]
        gap <- .ynow_fni_mx_min_gap(trig_spans[[tid]], ent_spans)
        dwt <- if (is.finite(gap)) ynow_fni_matrix_distance_weight(gap) else 0.85
        mx <- ynow_fni_matrix_add_edge(
          mx, tid, eid,
          edge_type = "cooccur",
          weight_lexicon = ynow_fni_matrix_lexicon_prior(
            "cooccur",
            entity_source = src,
            trigger_kind = tr$kind %||% "mention",
            has_role_cue = any(vapply(cands, function(c) isTRUE(c$has_role_cue), logical(1))),
            association_weight = assoc_hit$weight,
            lexicon = lexicon
          ),
          weight_distance = dwt,
          para_id = pid,
          period = period
        )
      }
    }
    for (ih in row$industry_hits %||% list()) {
      iid <- .ynow_fni_mx_chr(ih$node_id)
      if (!nzchar(iid)) {
        iid <- ynow_fni_matrix_node_id(
          "industry",
          .ynow_fni_mx_chr(ih$industry_key),
          .ynow_fni_mx_chr(ih$term)
        )
      }
      mx <- ynow_fni_matrix_upsert_node(
        mx, iid, "industry",
        label = .ynow_fni_mx_chr(ih$term),
        meta = list(industry_key = ih$industry_key, source = "industry")
      )
      ih_spans <- ih$char_offsets %||% list(list(start = ih$char_start, end = ih$char_end))
      for (tid in trig_ids) {
        gap <- .ynow_fni_mx_min_gap(trig_spans[[tid]], ih_spans)
        dwt <- if (is.finite(gap)) ynow_fni_matrix_distance_weight(gap) else 0.85
        mx <- ynow_fni_matrix_add_edge(
          mx, tid, iid,
          edge_type = "industry_link",
          weight_lexicon = ynow_fni_matrix_lexicon_prior(
            "industry_link",
            entity_source = "industry",
            lexicon = lexicon
          ),
          weight_distance = dwt,
          para_id = pid,
          period = period
        )
      }
    }
  }
  # Score edges
  if (length(mx$edges)) {
    for (k in names(mx$edges)) {
      e <- mx$edges[[k]]
      e$score_raw <- ynow_fni_matrix_raw_score(
        e$weight_lexicon, e$count, e$weight_distance
      )
      mx$edges[[k]] <- e
    }
  }
  mx$meta$edge_count <- length(mx$edges)
  mx$meta$node_count <- length(mx$nodes)
  mx$status <- if (length(mx$edges)) "ok" else "empty"
  mx$stage <- "matrix_build"
  mx
}

#' Run probability comparisons for entity→role and trigger→stance slices.
ynow_fni_stage_matrix_compare <- function(matrix) {
  if (!is.list(matrix)) matrix <- ynow_fni_assoc_matrix_empty()
  compares <- list()
  edges <- matrix$edges %||% list()
  # Group role_link by entity i
  role_edges <- Filter(function(e) identical(e$edge_type, "role_link"), edges)
  by_ent <- list()
  for (e in role_edges) {
    key <- e$i
    by_ent[[key]] <- c(by_ent[[key]] %||% list(), list(e))
  }
  for (ent_id in names(by_ent)) {
    els <- by_ent[[ent_id]]
    cands <- lapply(els, function(e) {
      role <- sub("^role:", "", e$j)
      list(
        id = e$j,
        label = role,
        role_or_polarity = role,
        score_raw = e$score_raw,
        edge = e
      )
    })
    cmp <- ynow_fni_matrix_compare(
      cands,
      compare_key = paste0("entity_role:", ent_id)
    )
    cmp$slice <- "entity_role"
    cmp$entity_id <- ent_id
    cmp$support_para_ids <- unique(unlist(lapply(els, function(e) e$support_para_ids), use.names = FALSE))
    compares[[length(compares) + 1L]] <- cmp
  }
  # Group stance_link by trigger i
  stance_edges <- Filter(function(e) identical(e$edge_type, "stance_link"), edges)
  by_tr <- list()
  for (e in stance_edges) {
    key <- e$i
    by_tr[[key]] <- c(by_tr[[key]] %||% list(), list(e))
  }
  for (tid in names(by_tr)) {
    els <- by_tr[[tid]]
    cands <- lapply(els, function(e) {
      pol <- sub("^stance:", "", e$j)
      list(
        id = e$j,
        label = pol,
        role_or_polarity = pol,
        score_raw = e$score_raw,
        edge = e
      )
    })
    cmp <- ynow_fni_matrix_compare(
      cands,
      compare_key = paste0("trigger_stance:", tid)
    )
    cmp$slice <- "trigger_stance"
    cmp$trigger_id <- tid
    cmp$support_para_ids <- unique(unlist(lapply(els, function(e) e$support_para_ids), use.names = FALSE))
    compares[[length(compares) + 1L]] <- cmp
  }
  matrix$compares <- compares
  matrix$stage <- "matrix_compare"
  matrix$status <- if (length(matrix$edges)) "ok" else .ynow_fni_mx_chr(matrix$status, "empty")
  matrix$meta$compare_count <- length(compares)
  matrix$meta$ui_hidden <- TRUE
  matrix
}

#' Operator-only matrix dump. Never called for the default UI.
#' Enabled only when YNOW_FNI_EXPORT_MATRIX=1.
ynow_fni_matrix_export <- function(matrix, export_dir = NULL) {
  if (!identical(Sys.getenv("YNOW_FNI_EXPORT_MATRIX", ""), "1")) return("")
  if (!is.list(matrix)) return("")
  dir <- as.character(export_dir %||% Sys.getenv("YNOW_FNI_MATRIX_EXPORT_DIR", unset = tempdir()))[1]
  if (!nzchar(dir)) dir <- tempdir()
  if (!dir.exists(dir)) {
    ok <- dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    if (!isTRUE(ok) && !dir.exists(dir)) return("")
  }
  stamp <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
  period <- gsub("[^A-Za-z0-9._-]+", "_", .ynow_fni_mx_chr(matrix$period, "doc"))
  path <- file.path(dir, paste0("fni_assoc_matrix_", period, "_", stamp, ".json"))
  payload <- matrix
  payload$meta$ui_hidden <- TRUE
  payload$meta$export <- "operator_only"
  txt <- tryCatch(
    jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", pretty = TRUE),
    error = function(e) NULL
  )
  if (is.null(txt)) return("")
  writeLines(txt, path, useBytes = TRUE)
  path
}

#' Schema check for tests.
ynow_fni_assoc_matrix_validate <- function(matrix) {
  if (!is.list(matrix)) return(list(ok = FALSE, reason = "not_a_list"))
  need <- c("version", "nodes", "edges", "compares", "meta")
  missing <- need[!need %in% names(matrix)]
  if (length(missing)) {
    return(list(ok = FALSE, reason = paste("missing", paste(missing, collapse = ","))))
  }
  if (!isTRUE(matrix$meta$ui_hidden %||% FALSE)) {
    return(list(ok = FALSE, reason = "ui_hidden_flag_required"))
  }
  list(
    ok = TRUE,
    reason = "",
    node_count = length(matrix$nodes %||% list()),
    edge_count = length(matrix$edges %||% list()),
    compare_count = length(matrix$compares %||% list())
  )
}
