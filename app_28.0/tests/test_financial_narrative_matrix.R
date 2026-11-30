# FNI lexicon packages + association-matrix calibration (no LLM, no UI matrix).
# Run: cd app_28.0 && Rscript tests/test_financial_narrative_matrix.R
Sys.setenv(
  YNOW_DEBUG_SKIP_PY = "1",
  YNOW_AI_QUAL_ENABLED = "0",
  YNOW_AI_QUAL_MOCK = "0",
  YNOW_FNI_EXPORT_MATRIX = "0"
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
source("financial_narrative_normalize.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon_packs.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_associate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_assoc_matrix.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_aggregate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_pipeline.R", local = TRUE, encoding = "UTF-8")

edge_of <- function(mx, i_has, j_has, edge_type) {
  hits <- Filter(function(e) {
    identical(e$edge_type, edge_type) &&
      grepl(i_has, e$i, fixed = TRUE) &&
      grepl(j_has, e$j, fixed = TRUE)
  }, mx$edges)
  if (!length(hits)) NULL else hits[[1]]
}

# --- calibration primitives ---
probs <- ynow_fni_matrix_softmax(c(2, 1, 0.5), tau = 0.80)
check("softmax sums to 1", length(probs) == 3L && abs(sum(probs) - 1) < 1e-9)

clear <- ynow_fni_matrix_compare(list(
  list(id = "role:customer", label = "customer", score_raw = 2.0),
  list(id = "role:upstream", label = "upstream", score_raw = 0.2)
))
check("clear margin picks customer", {
  !isTRUE(clear$abstain) && identical(clear$winner, "customer") &&
    is.finite(clear$margin) && clear$margin >= 0.18
})

thin <- ynow_fni_matrix_compare(list(
  list(id = "stance:up:增強", label = "up:增強", score_raw = 1.05),
  list(id = "stance:weaker:趨緩", label = "weaker:趨緩", score_raw = 1.00)
))
check("thin margin abstains", isTRUE(thin$abstain) && identical(thin$reason, "margin_too_small"))

low <- ynow_fni_matrix_compare(list(
  list(id = "role:unknown", label = "unknown", score_raw = 0.05)
))
check("singleton below support floor abstains", {
  isTRUE(low$abstain) && identical(low$reason, "below_support_floor")
})
high <- ynow_fni_matrix_compare(list(
  list(id = "role:customer", label = "customer", score_raw = 1.2)
))
check("singleton above support floor is p=1", {
  !isTRUE(high$abstain) && identical(high$winner, "customer") &&
    isTRUE(abs(high$candidates[[1]]$p - 1) < 1e-9)
})

check("distance decay is monotone in character distance", {
  ynow_fni_matrix_distance_weight(0) > ynow_fni_matrix_distance_weight(72) &&
    ynow_fni_matrix_distance_weight(72) > ynow_fni_matrix_distance_weight(400)
})

gz_w <- ynow_fni_matrix_lexicon_prior(
  "cooccur", entity_source = "gazetteer", association_weight = 1.55
)
heur_w <- ynow_fni_matrix_lexicon_prior(
  "cooccur", entity_source = "heuristic"
)
check("gazetteer prior beats heuristic prior", gz_w > heur_w && heur_w < 1)

# --- paragraph fixtures ---
lex_pkg <- ynow_fni_lexicon_load(industry_key = "sc.Packaging")
text_pkg <- paste(
  "先進封裝在手訂單增強，主要客戶為 Apple。",
  "",
  "在手訂單：增強與趨緩並陳。",
  "",
  "在手訂單方面，主要客戶與供應商都點名台積電。",
  "",
  "資本支出維持，主要客戶為星河新創公司。",
  sep = "\n"
)
norm <- ynow_fni_stage_normalize(text_pkg)
seg <- ynow_fni_stage_segment(norm$normalized_text)
assoc <- ynow_fni_stage_associate(seg$paragraphs, lexicon = lex_pkg)
mx <- ynow_fni_stage_matrix_compare(
  ynow_fni_stage_matrix_build(assoc, period = "2024Q3", lexicon = lex_pkg)
)

rows <- Filter(function(r) identical(r$status, "ok"), assoc$rows)
apple_row <- Filter(function(r) {
  any(vapply(r$entities, function(e) identical(e$name, "Apple"), logical(1)))
}, rows)
check("Apple gazetteer hit with customer cue", {
  length(apple_row) == 1L &&
    identical(apple_row[[1]]$entities[[1]]$source %||% 
      Filter(function(e) identical(e$name, "Apple"), apple_row[[1]]$entities)[[1]]$source,
      "gazetteer")
})
apple <- Filter(function(e) identical(e$name, "Apple"), apple_row[[1]]$entities)[[1]]
check("Apple node id is entity:us:Apple", identical(apple$node_id, "entity:us:Apple"))

ind <- unlist(lapply(rows, function(r) r$industry_hits), recursive = FALSE)
check("packaging industry noun 先進封裝 hits only that pack", {
  any(vapply(ind, function(h) {
    identical(h$term, "先進封裝") && identical(h$industry_key, "sc.Packaging")
  }, logical(1)))
})

foundry <- ynow_fni_lexicon_load(industry_key = "sc.Foundry")
assoc_f <- ynow_fni_stage_associate(seg$paragraphs, lexicon = foundry)
ind_f <- unlist(lapply(assoc_f$rows, function(r) r$industry_hits), recursive = FALSE)
check("foundry pack does not absorb 先進封裝", {
  !any(vapply(ind_f, function(h) identical(h$term %||% "", "先進封裝"), logical(1)))
})

check("matrix keeps industry_link and cooccur edges", {
  any(vapply(mx$edges, function(e) identical(e$edge_type, "industry_link"), logical(1))) &&
    any(vapply(mx$edges, function(e) identical(e$edge_type, "cooccur"), logical(1))) &&
    any(vapply(mx$edges, function(e) identical(e$edge_type, "role_link"), logical(1))) &&
    any(vapply(mx$edges, function(e) identical(e$edge_type, "stance_link"), logical(1)))
})
check("industry node id uses industry_key", {
  any(vapply(mx$nodes, function(n) {
    identical(n$family, "industry") && grepl("^industry:sc.Packaging:", n$id)
  }, logical(1)))
})

apple_edge <- edge_of(mx, "trigger:", "entity:us:Apple", "cooccur")
heur_edge <- NULL
for (e in mx$edges) {
  if (identical(e$edge_type, "cooccur") && grepl("entity:heur:", e$j, fixed = TRUE)) {
    heur_edge <- e
    break
  }
}
check("Apple cooccur prior exceeds heuristic cooccur prior", {
  !is.null(apple_edge) && !is.null(heur_edge) &&
    apple_edge$weight_lexicon > heur_edge$weight_lexicon &&
    apple_edge$weight_lexicon >= 1.55
})
check("cooccur edges carry distance decay below 1 when spans are apart", {
  dists <- vapply(mx$edges, function(e) {
    if (!identical(e$edge_type, "cooccur")) return(NA_real_)
    as.numeric(e$weight_distance)
  }, numeric(1))
  dists <- dists[is.finite(dists)]
  length(dists) >= 1L && any(dists < 0.999)
})

tsmc_cmp <- Filter(function(c) {
  identical(c$slice, "entity_role") && grepl("台積電", c$entity_id %||% "", fixed = TRUE)
}, mx$compares)
check("conflicting customer/upstream cues abstain for 台積電", {
  length(tsmc_cmp) >= 1L && isTRUE(tsmc_cmp[[1]]$abstain)
})

apple_cmp <- Filter(function(c) {
  identical(c$slice, "entity_role") && grepl("entity:us:Apple", c$entity_id %||% "", fixed = TRUE)
}, mx$compares)
check("Apple customer role does not abstain", {
  length(apple_cmp) >= 1L && !isTRUE(apple_cmp[[1]]$abstain) &&
    identical(apple_cmp[[1]]$winner, "customer")
})

mixed_only <- ynow_fni_stage_normalize("在手訂單：增強與趨緩並陳。")
mixed_seg <- ynow_fni_stage_segment(mixed_only$normalized_text)
mixed_assoc <- ynow_fni_stage_associate(mixed_seg$paragraphs, lexicon = lex_pkg)
mixed_mx <- ynow_fni_stage_matrix_compare(
  ynow_fni_stage_matrix_build(mixed_assoc, period = "2024Q3", lexicon = lex_pkg)
)
check("mixed 增強/趨緩 stance compare abstains", {
  any(vapply(mixed_mx$compares, function(c) {
    identical(c$slice, "trigger_stance") && isTRUE(c$abstain) &&
      identical(c$reason, "margin_too_small")
  }, logical(1)))
})

agg <- ynow_fni_stage_aggregate(
  assoc,
  normalized_text = norm$normalized_text,
  locale = "zh-TW",
  period = "2024Q3",
  matrix = mx
)
check("order pack keeps Apple as customer and drops abstained 台積電", {
  cust <- vapply(agg$order_pack$customers, function(x) x$name, character(1))
  "Apple" %in% cust && !("台積電" %in% cust)
})
check("findings stay evidence-grounded", {
  length(agg$findings) >= 1L && all(vapply(agg$findings, function(f) {
    isTRUE(ynow_fni_validate_finding(f, norm$normalized_text)$ok)
  }, logical(1)))
})

# Industry key wiring via helper when the ticker resolver exists.
resolve_industry_key_for_ticker <- function(ticker, market_mode = NULL, ...) "sc.Memory"
wired <- ynow_fni_resolve_industry_key("", ticker = "2330.TW", market_mode = "TW")
rm(resolve_industry_key_for_ticker)
check("industry resolver uses ticker helper when present", identical(wired, "sc.Memory"))

# Operator export only. User result must not carry the matrix.
export_dir <- file.path(tempdir(), paste0("fni_mx_", as.integer(Sys.time())))
dir.create(export_dir, showWarnings = FALSE)
Sys.setenv(YNOW_FNI_EXPORT_MATRIX = "1", YNOW_FNI_MATRIX_EXPORT_DIR = export_dir)
pipe <- ynow_fni_pipeline_run(
  text_pkg,
  locale = "zh-TW",
  period = "2024Q3",
  industry_key = "sc.Packaging"
)
Sys.unsetenv("YNOW_FNI_EXPORT_MATRIX")
exported <- list.files(export_dir, pattern = "^fni_assoc_matrix_.*\\.json$", full.names = TRUE)
check("export flag writes matrix JSON outside the user result", {
  length(exported) == 1L &&
    grepl("industry_link", paste(readLines(exported[[1]], warn = FALSE), collapse = "\n"), fixed = TRUE) &&
    is.null(pipe$result[["assoc_matrix"]]) &&
    isTRUE(pipe$result[["assoc_matrix_ui_hidden"]]) &&
    nzchar(pipe$matrix_export_path %||% "")
})

message(sprintf("\nPassed %d, Failed %d", ok, bad))
if (bad > 0L) quit(status = 1L)
