#!/usr/bin/env Rscript
# Accumulate US + TW FNI bodies and propose situation-tied stance cues.
# No LLM. Preferred ingest sources only (same path as the app).
#
# From the repo root:
#   Rscript scripts/fni_stance_accumulate.R --seed 20261202 --n-per 2
#
# Writes gitignored JSONL under app_28.0/data/fni_stance_accumulate/.
# Review proposals, then land phrases that repeat a line the 法說／earnings
# materials disclosed about orders, customers, supply chain, or results.
# Do not land bare growth, 增加, 減少, or 下降.

args <- commandArgs(trailingOnly = TRUE)
opt <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i) || i >= length(args)) return(default)
  args[[i + 1L]]
}
seed <- suppressWarnings(as.integer(opt("--seed", "20261202")))
n_per <- suppressWarnings(as.integer(opt("--n-per", "2")))
force <- !("--no-force" %in% args)

here <- function() {
  cmd <- commandArgs(trailingOnly = FALSE)
  file <- grep("^--file=", cmd, value = TRUE)
  if (length(file)) return(dirname(normalizePath(sub("^--file=", "", file[[1]]))))
  normalizePath(getwd())
}
script_dir <- here()
app_dir <- normalizePath(file.path(script_dir, "..", "app_28.0"), mustWork = TRUE)
setwd(app_dir)
py <- file.path(app_dir, ".ynow_venv", "bin", "python")
if (file.exists(py)) Sys.setenv(RETICULATE_PYTHON = py)

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

message("Sourcing ingest + FNI stages from ", app_dir)
source("seeking_alpha_earnings_call.R", local = FALSE, encoding = "UTF-8")
source("earnings_call_keyword_lexicon.R", local = FALSE, encoding = "UTF-8")
source("earnings_call_keyword_framework.R", local = FALSE, encoding = "UTF-8")
source("supply_chain_order_report.R", local = FALSE, encoding = "UTF-8")
source("web_crawler.R", local = FALSE, encoding = "UTF-8")
source("us_earnings_call.R", local = FALSE, encoding = "UTF-8")
source("fugle_earnings_call.R", local = FALSE, encoding = "UTF-8")
source("finmoconf_earnings_call.R", local = FALSE, encoding = "UTF-8")
source("tw_earnings_call.R", local = FALSE, encoding = "UTF-8")
source("earnings_call_catalog.R", local = FALSE, encoding = "UTF-8")
source("earnings_call_transcript_ingest.R", local = FALSE, encoding = "UTF-8")
source("financial_narrative_normalize.R", local = FALSE, encoding = "UTF-8")
source("financial_narrative_lexicon.R", local = FALSE, encoding = "UTF-8")
source("financial_narrative_associate.R", local = FALSE, encoding = "UTF-8")
source("fni_stance_accumulate.R", local = FALSE, encoding = "UTF-8")

out <- file.path(
  app_dir, "data", "fni_stance_accumulate",
  sprintf("run_%s.jsonl", seed)
)
proposal <- ynow_fni_stance_accumulate_run(
  seed = seed,
  n_per = n_per,
  out_path = out,
  force = force,
  sleep_sec = 0.5
)

ok_docs <- proposal$documents
message(sprintf(
  "seed=%s tickers=%s docs=%s paragraphs=%s lexicon_rows=%s watch_rows=%s",
  seed,
  paste(proposal$tickers, collapse = ","),
  ok_docs,
  proposal$paragraphs,
  length(proposal$lexicon_hits),
  length(proposal$watch_hits)
))
message("jsonl: ", proposal$out_path)
if (!is.null(proposal$proposals_path)) message("proposals: ", proposal$proposals_path)
for (hit in proposal$lexicon_hits) {
  message(sprintf(
    "  lexicon %s situation=%s polarity=%s n=%s score=%.2f",
    hit$id, hit$situation, hit$polarity, hit$n, hit$score
  ))
}
for (hit in proposal$watch_hits) {
  message(sprintf(
    "  watch %s situation=%s n=%s score=%.2f",
    hit$id, hit$situation, hit$n, hit$score
  ))
}
