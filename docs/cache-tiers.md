# Cache tiers

Reference for the live line in `app_28.0/web_crawler.R`.

## Tiers

| Tier | Payloads | Object | Max age |
| --- | --- | --- | --- |
| fast | quotes, Rf, FX | `.ynow_fast_cache` | 900 seconds |
| slow | statements, SEC notes, industry labels, logo colors | `.ynow_slow_cache` | 86400 seconds |

A local session keeps the fast tier in `cache_mem`. A hosted worker keeps the fast tier in `cache_disk` when `YNOW_CACHE_ROOT` or `YNOW_FAST_CACHE_DIR` is set, with the same 900 second max age. Workers on one host then share hits. That directory is `fast/` under the cache root. The slow statement cache is `slow/` under the same root.

## How to bind a fetch

Add the payload name to `.YNOW_CACHE_KIND_TIER` with value `fast` or `slow`. Call `ynow_memoise(fn, kind)`. That function is the only memoise call in `web_crawler.R`.

`ynow_cache_bind(kind, cache = NULL)` returns the cache for `kind`. When `kind` is `quote`, `rf`, or `fx`, and `cache` is `.ynow_slow_cache` or any cache whose directory is the slow directory, it signals `ynow_cache_tier_error`. It does not write.

`ynow_cache_put(kind, key, value, cache = NULL)` runs the same check, then `$set`.

## Keys and empty results

Memoise hashes the function arguments. A different ticker is a different key. US Rf and TW Rf are separate functions, so a market switch does not read the other market's yield.

`cached_scrape_financials` drops an empty statement result with `.drop_financials_cache_key`. `get_usd_twd_fx` and `.fetch_risk_free_rate_live` throw when the rate is missing, so memoise does not store it. `.cached_get_summary_data_valid` throws when the summary table is empty. `cached_get_summary_data` returns an empty frame to the caller and leaves that miss out of the fast cache.

Yahoo request spacing stays in `.ynow_yahoo_gate_acquire`. Do not add a second cache package for this split.

## Check

From `app_28.0/tests`, run:

```
YNOW_DEBUG_SKIP_PY=1 Rscript test_cache_tiers.R
```
