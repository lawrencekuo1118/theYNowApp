# ==========================================
# FNI qualitative aggregation → dimensions (workflow stage G)
# ==========================================
# Full design: docs/financial-narrative-traditional.md §5
# Declarative category→dimension matrix; evidence must validate.
# Phase 4 polishes templates / compare; Phase 1 wires real rows
# from associate (no LLM, no collapsed shortcut that skips F).

.YNOW_FNI_AGGREGATE_VERSION <- "aggregate-3"

.ynow_fni_ag_chr <- function(x, default = "") {
  v <- as.character(x %||% default)[1]
  if (!nzchar(v) || is.na(v)) default else v
}

#' Declarative map: trigger category → narrative dimension(s).
ynow_fni_category_dimension_matrix <- function() {
  list(
    order = c("growth_drivers"),
    customer = c("growth_drivers", "risk_factors"),
    supplier = c("risk_factors"),
    capex = c("capital_allocation"),
    outlook = c("management_guidance", "profitability_outlook"),
    guidance = c("management_guidance"),
    inventory = c("profitability_outlook", "risk_factors"),
    segment = c("growth_drivers")
  )
}

.ynow_fni_ag_claim_template <- function(category, locale, stance_polarity = "") {
  zh <- identical(as.character(locale)[1], "zh-TW")
  if (zh) {
    base <- switch(
      category,
      order = "訂單／能見度相關段落",
      customer = "客戶相關段落",
      supplier = "供應商／上游相關段落",
      capex = "資本支出／資本配置相關段落",
      outlook = "展望／指引相關段落",
      guidance = "管理層指引相關段落",
      "質性關聯段落"
    )
  } else {
    base <- switch(
      category,
      order = "Order / visibility paragraph",
      customer = "Customer-related paragraph",
      supplier = "Supplier / upstream paragraph",
      capex = "CapEx / capital-allocation paragraph",
      outlook = "Outlook / guidance paragraph",
      guidance = "Management-guidance paragraph",
      "Associated qualitative paragraph"
    )
  }
  pol <- .ynow_fni_ag_chr(stance_polarity)
  if (!nzchar(pol) || identical(pol, "neutral")) return(base)
  paste0(base, " (", pol, ")")
}

.ynow_fni_ag_polarity_from_stance <- function(stance_hits) {
  if (!length(stance_hits)) return("neutral")
  pols <- vapply(stance_hits, function(s) .ynow_fni_ag_chr(s$polarity, "neutral"), character(1))
  if (any(pols %in% c("down", "weaker", "cautious"))) {
    if (any(pols %in% c("up", "stronger", "confident"))) return("mixed")
    return("negative")
  }
  if (any(pols %in% c("up", "stronger", "confident"))) return("positive")
  "neutral"
}

.ynow_fni_ag_compares_for_para <- function(matrix, para_id, slice = "") {
  if (!is.list(matrix)) return(list())
  pid <- .ynow_fni_ag_chr(para_id)
  Filter(function(cmp) {
    if (nzchar(slice) && !identical(cmp$slice %||% "", slice)) return(FALSE)
    pids <- as.character(cmp$support_para_ids %||% character(0))
    !nzchar(pid) || pid %in% pids
  }, matrix$compares %||% list())
}

.ynow_fni_ag_polarity_token <- function(token) {
  tok <- tolower(strsplit(as.character(token %||% "")[1], ":", fixed = TRUE)[[1]][1])
  if (tok %in% c("up", "stronger", "confident")) return("positive")
  if (tok %in% c("down", "weaker", "cautious")) return("negative")
  "neutral"
}

#' Stance polarity from internal compares. NULL = no stance compare for this paragraph.
#' Abstain on every competing set → neutral (do not force a direction).
.ynow_fni_ag_polarity_from_matrix <- function(row, matrix) {
  cmps <- .ynow_fni_ag_compares_for_para(matrix, row$para_id, "trigger_stance")
  if (!length(cmps)) return(NULL)
  winners <- character(0)
  for (cmp in cmps) {
    if (isTRUE(cmp$abstain) || !nzchar(.ynow_fni_ag_chr(cmp$winner_id))) next
    tok <- sub("^stance:", "", .ynow_fni_ag_chr(cmp$winner_id))
    winners <- c(winners, .ynow_fni_ag_polarity_token(tok))
  }
  if (!length(winners)) return("neutral")
  winners <- unique(winners)
  dirs <- setdiff(winners, "neutral")
  if (!length(dirs)) return("neutral")
  if (length(dirs) > 1L) "mixed" else dirs[[1]]
}

#' Role after probability compare. Abstain → unknown (no forced fill).
.ynow_fni_ag_resolved_role <- function(entity, matrix, para_id = "") {
  nid <- .ynow_fni_ag_chr(entity$node_id)
  if (is.list(matrix) && nzchar(nid)) {
    for (cmp in .ynow_fni_ag_compares_for_para(matrix, para_id, "entity_role")) {
      if (!identical(.ynow_fni_ag_chr(cmp$entity_id), nid)) next
      if (isTRUE(cmp$abstain) || !nzchar(.ynow_fni_ag_chr(cmp$winner_id))) return("unknown")
      role <- sub("^role:", "", .ynow_fni_ag_chr(cmp$winner_id))
      return(if (nzchar(role)) role else "unknown")
    }
  }
  .ynow_fni_ag_chr(entity$role_hint, "unknown")
}

#' Lift finding confidence from internal p / margin (not shown in UI).
.ynow_fni_ag_confidence_from_matrix <- function(base_conf, matrix, para_id = "") {
  conf <- suppressWarnings(as.numeric(base_conf)[1])
  if (!is.finite(conf)) conf <- 0.5
  cmps <- .ynow_fni_ag_compares_for_para(matrix, para_id, "")
  if (!length(cmps)) return(min(0.85, conf))
  abstain <- vapply(cmps, function(cmp) isTRUE(cmp$abstain), logical(1))
  if (all(abstain)) return(min(0.55, conf))
  margins <- vapply(cmps[!abstain], function(cmp) {
    v <- suppressWarnings(as.numeric(cmp$margin)[1])
    if (!is.finite(v) || v < 0) 0 else min(v, 1)
  }, numeric(1))
  ps <- vapply(cmps[!abstain], function(cmp) {
    vals <- vapply(cmp$candidates %||% list(), function(c) {
      suppressWarnings(as.numeric(c$p)[1])
    }, numeric(1))
    vals <- vals[is.finite(vals)]
    if (!length(vals)) 0 else max(vals)
  }, numeric(1))
  conf <- conf + min(0.12, mean(margins) * 0.35) + min(0.06, mean(ps) * 0.06)
  min(0.88, conf)
}

#' Build findings from association rows (rule-based).
ynow_fni_aggregate_association_rows <- function(rows,
                                               normalized_text,
                                               locale = "en",
                                               period = "",
                                               source_label = "",
                                               matrix = NULL) {
  locale <- if (identical(as.character(locale)[1], "zh-TW")) "zh-TW" else "en"
  dim_matrix <- ynow_fni_category_dimension_matrix()
  findings <- list()
  active <- Filter(function(r) identical(r$status %||% "", "ok"), rows %||% list())
  for (row in active) {
    cats <- as.character(row$categories %||% character(0))
    if (!length(cats)) cats <- "outlook"
    quote <- .ynow_fni_ag_chr(row$evidence_quote)
    if (!nzchar(quote)) next
    pol_mx <- .ynow_fni_ag_polarity_from_matrix(row, matrix)
    pol <- if (!is.null(pol_mx)) pol_mx else .ynow_fni_ag_polarity_from_stance(row$stance %||% list())
    conf <- 0.48
    if (length(row$entities)) conf <- conf + 0.05
    if (length(row$stance) && !identical(pol, "neutral")) conf <- conf + 0.04
    if (any(vapply(row$entities %||% list(), function(e) {
      identical(.ynow_fni_ag_chr(e$source), "gazetteer")
    }, logical(1)))) {
      conf <- conf + 0.10
    }
    if (length(row$industry_hits %||% list())) conf <- conf + 0.04
    if (any(vapply(row$traps %||% list(), function(t) {
      identical(.ynow_fni_ag_chr(t$id), "summary_only")
    }, logical(1)))) {
      conf <- conf - 0.05
    }
    conf <- .ynow_fni_ag_confidence_from_matrix(conf, matrix, para_id = row$para_id)
    conf <- min(0.88, max(0.2, conf))
    dims_seen <- character(0)
    for (cat in cats) {
      dims <- dim_matrix[[cat]] %||% "growth_drivers"
      for (dim in dims) {
        key <- paste(dim, cat, sep = "|")
        if (key %in% dims_seen) next
        dims_seen <- c(dims_seen, key)
        f <- ynow_fni_empty_finding(dim)
        f$claim <- .ynow_fni_ag_claim_template(cat, locale, pol)
        f$evidence_quote <- quote
        f$polarity <- pol
        f$confidence <- conf
        f$evidence_source <- .ynow_fni_ag_chr(source_label, "associate")
        f$period <- .ynow_fni_ag_chr(period)
        stance_note <- if (!is.null(pol_mx) && identical(pol, "neutral") && length(row$stance %||% list())) {
          "stance_unresolved"
        } else {
          "stance_set"
        }
        f$notes <- paste0(
          "pipeline_associate+matrix;",
          "cats=", paste(cats, collapse = ","),
          ";entities=", length(row$entities %||% list()),
          ";", stance_note
        )
        v <- ynow_fni_validate_finding(f, normalized_text)
        if (isTRUE(v$ok)) findings[[length(findings) + 1L]] <- v$finding
      }
    }
  }
  findings
}

#' Order-research pack from the same association rows (BBLab reuse).
ynow_fni_aggregate_order_pack <- function(rows, matrix = NULL) {
  cust <- list()
  supp <- list()
  order_notes <- character(0)
  for (row in rows %||% list()) {
    if (!identical(row$status %||% "", "ok")) next
    cats <- as.character(row$categories %||% character(0))
    if ("order" %in% cats) {
      order_notes <- c(order_notes, .ynow_fni_ag_chr(row$evidence_quote))
    }
    for (e in row$entities %||% list()) {
      nm <- .ynow_fni_ag_chr(e$name)
      if (!nzchar(nm)) next
      role <- .ynow_fni_ag_resolved_role(e, matrix, row$para_id)
      item <- list(
        name = nm,
        role_hint = role,
        source = .ynow_fni_ag_chr(e$source),
        evidence = .ynow_fni_ag_chr(row$evidence_quote)
      )
      if (identical(role, "customer")) cust[[length(cust) + 1L]] <- item
      else if (identical(role, "upstream")) supp[[length(supp) + 1L]] <- item
    }
  }
  list(
    customers = cust,
    upstream_suppliers = supp,
    order_notes = unique(order_notes[nzchar(order_notes)])
  )
}

#' Stage G — aggregate association rows → dimension findings + packs.
ynow_fni_stage_aggregate <- function(associate_result,
                                     normalized_text,
                                     locale = "en",
                                     period = "",
                                     source_label = "",
                                     matrix = NULL) {
  rows <- if (is.list(associate_result)) associate_result$rows %||% list() else list()
  findings <- ynow_fni_aggregate_association_rows(
    rows,
    normalized_text = normalized_text,
    locale = locale,
    period = period,
    source_label = source_label,
    matrix = matrix
  )
  pack <- ynow_fni_aggregate_order_pack(rows, matrix = matrix)
  summary <- if (identical(as.character(locale)[1], "zh-TW")) {
    sprintf(
      "傳統質性流程（擷取→正規化→段落→詞庫關聯→彙總）：%d 則發現。未使用 LLM。",
      length(findings)
    )
  } else {
    sprintf(
      "Traditional qualitative pipeline (ingest→normalize→segment→associate→aggregate): %d finding(s). No LLM.",
      length(findings)
    )
  }
  list(
    ok = TRUE,
    stage = "aggregate",
    version = .YNOW_FNI_AGGREGATE_VERSION,
    status = if (length(findings)) "ok" else "empty_findings",
    summary = summary,
    findings = findings,
    order_pack = pack,
    mode = "traditional_pipeline",
    model = "rule_based_lexicon",
    prompt_version = .YNOW_FNI_AGGREGATE_VERSION
  )
}
