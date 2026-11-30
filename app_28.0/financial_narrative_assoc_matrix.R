# ==========================================
# FNI vocabulary association matrix + probability compare (internal)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §4.4
# Product logic includes the FULL matrix and probability comparisons.
# UI must NOT render the matrix — qualitative outcomes only.
# P1 scaffolds schema + stage hooks; P3–P4 fill priors / calibration.

.YNOW_FNI_ASSOC_MATRIX_VERSION <- "assoc-matrix-1"

# Engineering defaults (not academic standards); tune in P4 with fixtures.
.YNOW_FNI_MATRIX_TAU <- 1.0
.YNOW_FNI_MATRIX_DELTA <- 0.12
.YNOW_FNI_MATRIX_KAPPA <- 80
.YNOW_FNI_MATRIX_SUPPORT_FLOOR <- 0.05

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
  # Keep stronger lexicon / closer distance.
  cur$weight_lexicon <- max(
    .ynow_fni_mx_num(cur$weight_lexicon, 1),
    .ynow_fni_mx_num(weight_lexicon, 1)
  )
  cur$weight_distance <- max(
    .ynow_fni_mx_num(cur$weight_distance, 0),
    .ynow_fni_mx_num(weight_distance, 0)
  )
  pid <- .ynow_fni_mx_chr(para_id)
  if (nzchar(pid)) {
    cur$support_para_ids <- unique(c(as.character(cur$support_para_ids %||% character(0)), pid))
  }
  matrix$edges[[key]] <- cur
  matrix
}

#' Lexicon prior weight for an edge family (engineering defaults).
ynow_fni_matrix_lexicon_prior <- function(edge_type,
                                          entity_source = "",
                                          trigger_kind = "mention",
                                          has_role_cue = FALSE) {
  base <- switch(
    .ynow_fni_mx_chr(edge_type, "cooccur"),
    prior = 1.25,
    role_link = 1.15,
    stance_link = 1.0,
    industry_link = 1.1,
    cooccur = 1.0,
    1.0
  )
  src <- .ynow_fni_mx_chr(entity_source)
  if (identical(src, "gazetteer")) base <- base * 1.35
  else if (identical(src, "industry")) base <- base * 1.2
  else if (identical(src, "heuristic")) base <- base * 0.75
  if (identical(.ynow_fni_mx_chr(trigger_kind), "constraint")) base <- base * 0.9
  if (isTRUE(has_role_cue)) base <- base * 1.2
  base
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
  probs <- ynow_fni_matrix_softmax(scores)
  for (i in seq_along(cands)) {
    cands[[i]]$p <- probs[[i]]
  }
  ord <- order(probs, decreasing = TRUE, na.last = TRUE)
  best <- cands[[ord[[1]]]]
  p1 <- .ynow_fni_mx_num(best$p, 0)
  p2 <- if (length(ord) >= 2L) .ynow_fni_mx_num(cands[[ord[[2]]]]$p, 0) else 0
  margin <- p1 - p2
  abstain <- isTRUE(p1 < floor) || isTRUE(margin < delta) || !is.finite(p1)
  list(
    compare_key = .ynow_fni_mx_chr(compare_key),
    candidates = cands,
    winner = if (isTRUE(abstain)) "" else .ynow_fni_mx_chr(best$label %||% best$id %||% best$role_or_polarity),
    winner_id = if (isTRUE(abstain)) "" else .ynow_fni_mx_chr(best$id),
    margin = margin,
    abstain = abstain,
    reason = if (isTRUE(abstain)) {
      if (isTRUE(p1 < floor)) "below_support_floor" else "margin_too_small"
    } else {
      "ok"
    }
  )
}

#' Build nodes/edges from paragraph association rows (stage F₂ build).
ynow_fni_stage_matrix_build <- function(associate_result,
                                        period = "",
                                        doc_id = "") {
  mx <- ynow_fni_assoc_matrix_empty(doc_id = doc_id, period = period)
  rows <- if (is.list(associate_result)) associate_result$rows %||% list() else list()
  for (row in rows) {
    if (!identical(row$status %||% "", "ok")) next
    if (!nzchar(.ynow_fni_mx_chr(row$evidence_quote))) next
    pid <- .ynow_fni_mx_chr(row$para_id)
    trig_ids <- character(0)
    for (tr in row$triggers %||% list()) {
      tid <- ynow_fni_matrix_node_id(
        "trigger",
        .ynow_fni_mx_chr(tr$category, "mention"),
        .ynow_fni_mx_chr(tr$id %||% tr$pattern)
      )
      mx <- ynow_fni_matrix_upsert_node(
        mx, tid, "trigger",
        label = .ynow_fni_mx_chr(tr$pattern),
        meta = list(category = tr$category, kind = tr$kind %||% "mention")
      )
      trig_ids <- c(trig_ids, tid)
      cat_id <- ynow_fni_matrix_node_id("category", .ynow_fni_mx_chr(tr$category, "mention"))
      mx <- ynow_fni_matrix_upsert_node(mx, cat_id, "category", label = tr$category)
      mx <- ynow_fni_matrix_add_edge(
        mx, tid, cat_id,
        edge_type = "prior",
        weight_lexicon = 1.1,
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
        meta = list(polarity = st$polarity, intensity = st$intensity)
      )
      for (tid in trig_ids) {
        mx <- ynow_fni_matrix_add_edge(
          mx, tid, sid,
          edge_type = "stance_link",
          weight_lexicon = ynow_fni_matrix_lexicon_prior("stance_link"),
          weight_distance = 1,
          para_id = pid,
          period = period
        )
      }
    }
    has_role_cue <- length(row$role_cues %||% list()) > 0L
    for (ent in row$entities %||% list()) {
      src <- .ynow_fni_mx_chr(ent$source, "heuristic")
      eid <- ynow_fni_matrix_node_id(
        "entity",
        if (identical(src, "gazetteer")) "gz" else if (identical(src, "industry")) "ind" else "heur",
        .ynow_fni_mx_chr(ent$name)
      )
      mx <- ynow_fni_matrix_upsert_node(
        mx, eid, "entity",
        label = .ynow_fni_mx_chr(ent$name),
        meta = list(source = src, role_hint = ent$role_hint)
      )
      role <- .ynow_fni_mx_chr(ent$role_hint, "unknown")
      rid <- ynow_fni_matrix_node_id("role", role)
      mx <- ynow_fni_matrix_upsert_node(mx, rid, "role", label = role)
      w <- ynow_fni_matrix_lexicon_prior(
        "role_link",
        entity_source = src,
        has_role_cue = has_role_cue
      )
      mx <- ynow_fni_matrix_add_edge(
        mx, eid, rid,
        edge_type = "role_link",
        weight_lexicon = w,
        para_id = pid,
        period = period
      )
      for (tid in trig_ids) {
        mx <- ynow_fni_matrix_add_edge(
          mx, tid, eid,
          edge_type = "cooccur",
          weight_lexicon = ynow_fni_matrix_lexicon_prior(
            "cooccur",
            entity_source = src,
            has_role_cue = has_role_cue
          ),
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
      list(
        id = e$j,
        label = e$j,
        role_or_polarity = sub("^role:", "", e$j),
        score_raw = e$score_raw,
        edge = e
      )
    })
    compares[[length(compares) + 1L]] <- ynow_fni_matrix_compare(
      cands,
      compare_key = paste0("entity_role:", ent_id)
    )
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
      list(
        id = e$j,
        label = e$j,
        role_or_polarity = sub("^stance:", "", e$j),
        score_raw = e$score_raw,
        edge = e
      )
    })
    compares[[length(compares) + 1L]] <- ynow_fni_matrix_compare(
      cands,
      compare_key = paste0("trigger_stance:", tid)
    )
  }
  matrix$compares <- compares
  matrix$stage <- "matrix_compare"
  matrix$status <- if (length(matrix$edges)) "ok" else .ynow_fni_mx_chr(matrix$status, "empty")
  matrix$meta$compare_count <- length(compares)
  matrix$meta$ui_hidden <- TRUE
  matrix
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
