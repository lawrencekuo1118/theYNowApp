# ==========================================
# global.R - 初始化與環境設定（app_28.0）
# ==========================================

# Optional writable lib (Cloud Agent / local) so future etc. resolve before p_load.
.ynow_extra_lib <- file.path("..", ".R", "library")
if (!dir.exists(.ynow_extra_lib)) .ynow_extra_lib <- file.path(".R", "library")
if (dir.exists(.ynow_extra_lib)) {
  .libPaths(c(normalizePath(.ynow_extra_lib, mustWork = FALSE), .libPaths()))
}

# 🐍 Python：本機可選 .ynow_venv；雲端延遲以 py_require / uv 安裝（Listen 之後）
Sys.setenv(RETICULATE_PYTHON = "")
env_dir <- "./.ynow_venv"
python_path <- file.path(env_dir, "bin", "python")

# Shared hosted-connect detector (Posit Connect on shinyapps.io).
if (!exists(".ynow_is_hosted_connect", mode = "function", inherits = FALSE)) {
  .ynow_is_hosted_connect <- function() {
    wd <- tryCatch(normalizePath(getwd(), mustWork = FALSE), error = function(e) getwd())
    nzchar(Sys.getenv("SHINY_SERVER_VERSION")) ||
      grepl("shinyapps", Sys.getenv("HOSTNAME"), ignore.case = TRUE) ||
      grepl("shinyapps", Sys.getenv("R_CONFIG_ACTIVE"), ignore.case = TRUE) ||
      identical(Sys.getenv("FORCE_SHINYAPPS_PYTHON"), "1") ||
      grepl("/srv/connect/apps", wd, fixed = TRUE) ||
      (identical(Sys.getenv("USER"), "shiny") && dir.exists("/srv/connect"))
  }
}
on_shinyapps <- isTRUE(.ynow_is_hosted_connect())

# Never let uv download a managed CPython while the worker is still booting.
# Cold-start installs blocked Listening and timed out Safari / curl.
# Also block when there is no local venv (hosted mis-detect / bare image).
if (isTRUE(on_shinyapps) || !file.exists(python_path)) {
  Sys.setenv(
    UV_PYTHON_DOWNLOADS = "never",
    RETICULATE_USE_MANAGED_VENV = "false"
  )
}

if (file.exists(python_path) && !on_shinyapps) {
  Sys.setenv(RETICULATE_PYTHON = python_path)
} else {
  # 雲端：勿指向不存在的 Python；延遲到 .ynow_ensure_python()
  Sys.unsetenv("RETICULATE_PYTHON")
}

# knitr 設定（適用於 R Markdown）
knitr::opts_chunk$set(comment = NA)
knitr::opts_knit$set(global.par = TRUE)

# 全域選項：避免科學記號、數字位數、輸出寬度
options(scipen = 20, digits = 4, width = 90)

# 📚 套件安裝與載入 --------------------------------------------------------
# Ensure Postgres account-store / async packages are present for rsconnect snapshots + runtime.
if (file.exists("ynow_forced_deps.R")) {
  tryCatch(
    source("ynow_forced_deps.R", local = FALSE, encoding = "UTF-8"),
    error = function(e) {
      warning(
        "ynow_forced_deps.R failed (install RPostgres/pool/sodium/future before deploy): ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}

pacman::p_load(
  # 1. 核心資料處理 (Data Wrangling)
  tidyverse, dplyr, stringr, purrr, magrittr, glue, jsonlite,

  # 2. 視覺化與報表 (Visualization & Reporting)
  # pagedown stays out of boot p_load: chrome_print / find_chrome are PDF-only
  # and must never run while the worker is sourcing (shinyapps has no usable
  # headless Chrome on the Listen path). Snapshot via ynow_forced_deps.R;
  # runtime load is lazy inside render_report_pdf().
  ggplot2, ggrepel, plotly, DT, rmarkdown, knitr, scales,

  # 3. 網頁與 Python 整合（雲端版不依賴 chromote / Chrome）
  rvest, xml2, reticulate,

  # 4. Shiny 框架與 UI 元件 (Shiny & UI)
  shiny, shinydashboard, shinyjs, shinycustomloader, shinyWidgets, shinyBS, shinycssloaders,

  # 5. 效能優化與快取 (Performance & Cache)
  memoise, cachem, TTR, httr2, digest,

  # 5b. Supabase Postgres account store + password hashing
  DBI, RPostgres, pool, sodium, openssl,

  # 6. 非阻塞並行任務 (ExtendedTask / future_promise — ≥2 features concurrent)
  future, promises, later, callr
)

# jsonlite masks shiny::validate after p_load order; restore Shiny's for need()/render*
validate <- shiny::validate
need <- shiny::need

# ==========================================
# 🐍 綁定 Python（延遲初始化）
# ==========================================
# Do NOT call reticulate::py_require() / py_config() synchronously here on
# shinyapps.io. Each cold start was downloading uv + CPython (~33MiB) + packages
# before Shiny could Listen, so Safari / curl saw "server stopped responding".
# Install and bind Python on first real use via .ynow_ensure_python().
.ynow_py_pkgs <- c(
  "pandas", "numpy", "yfinance==0.2.66", "requests", "beautifulsoup4", "lxml",
  "peewee", "platformdirs", "frozendict", "multitasking", "html5lib", "curl_cffi",
  "xlrd", "Pillow", "pypdf"
)
# Keep the old name for any callers that still read `py_pkgs`.
py_pkgs <- .ynow_py_pkgs
.ynow_python_ready <- FALSE
# Armed by shinyApp(onStart=...) after Listening. Until then, refuse uv installs.
.ynow_python_install_armed <- FALSE
.ynow_arm_python_install <- function() {
  .ynow_python_install_armed <<- TRUE
  invisible(TRUE)
}

.ynow_ensure_python <- function() {
  if (identical(Sys.getenv("YNOW_DEBUG_SKIP_PY"), "1")) return(FALSE)
  if (isTRUE(.ynow_python_ready)) {
    return(isTRUE(tryCatch(
      reticulate::py_available(initialize = FALSE),
      error = function(e) FALSE
    )))
  }
  # Hosted / no-venv: never download CPython while the worker is still sourcing.
  need_managed <- isTRUE(on_shinyapps) || !file.exists(python_path)
  if (isTRUE(need_managed) && !isTRUE(.ynow_python_install_armed)) {
    return(FALSE)
  }
  ok <- FALSE
  old_uv <- Sys.getenv("UV_PYTHON_DOWNLOADS", unset = NA_character_)
  old_managed <- Sys.getenv("RETICULATE_USE_MANAGED_VENV", unset = NA_character_)
  # Boot blocks downloads; re-enable only for an on-demand install after Listen.
  if (isTRUE(need_managed)) {
    Sys.setenv(
      UV_PYTHON_DOWNLOADS = "auto",
      RETICULATE_USE_MANAGED_VENV = "true"
    )
    on.exit({
      if (is.na(old_uv)) Sys.setenv(UV_PYTHON_DOWNLOADS = "never")
      else Sys.setenv(UV_PYTHON_DOWNLOADS = old_uv)
      if (is.na(old_managed)) Sys.setenv(RETICULATE_USE_MANAGED_VENV = "false")
      else Sys.setenv(RETICULATE_USE_MANAGED_VENV = old_managed)
    }, add = TRUE)
  }
  tryCatch({
    if (file.exists(python_path) && !on_shinyapps) {
      reticulate::use_virtualenv(env_dir, required = TRUE)
    } else {
      # shinyapps / other hosts without a local venv: install when first needed.
      reticulate::py_require(.ynow_py_pkgs, python_version = "3.11")
    }
    suppressMessages(reticulate::py_config())
    ok <- isTRUE(reticulate::py_available(initialize = FALSE))
  }, error = function(e) {
    message("Python initialization failed: ", conditionMessage(e))
    ok <<- FALSE
  })
  .ynow_python_ready <<- isTRUE(ok)
  isTRUE(ok)
}

if (file.exists(python_path) && !on_shinyapps) {
  tryCatch(
    reticulate::use_virtualenv(env_dir, required = TRUE),
    error = function(e) NULL
  )
} else if (identical(Sys.getenv("YNOW_DEBUG_SKIP_PY"), "1")) {
  # skip Python init (local parse / unit tests)
}
# else: defer — .ynow_ensure_python() runs from scrapers / TPEx / Yahoo fallbacks

# ==========================================
# 應用程式進入點與全域設定
# ==========================================
# local=TRUE：物件寫入「正在評估 global.R 的環境」（即 app.R 的評估環境）
source("debug_helpers.R", local = TRUE, encoding = "UTF-8")
# First-load JSONL tracer. No-op unless YNOW_PROSPECTING_LOAD_TRACE=1.
source("prospecting_load_trace.R", local = TRUE, encoding = "UTF-8")
source("setup.R", local = TRUE, encoding = "UTF-8")
source("market_profile.R", local = TRUE, encoding = "UTF-8")
source("ui_locale.R", local = TRUE, encoding = "UTF-8")
source("parameter_completeness.R", local = TRUE, encoding = "UTF-8")
source("price_alert.R", local = TRUE, encoding = "UTF-8")
source("stock_screener.R", local = TRUE, encoding = "UTF-8")
source("fs_locale_zh_tw.R", local = TRUE, encoding = "UTF-8")
source("statement_basis.R", local = TRUE, encoding = "UTF-8")
source("company_overview_locale.R", local = TRUE, encoding = "UTF-8")
# Local multisession workers each get their own tempdir(), so a session-only
# cache_disk is invisible to ExtendedTask jobs. Pin one host-local root before
# the caches are created. Hosted Connect already shares /tmp/ynow_cache.
# YNOW_CACHE_ROOT or YNOW_FORCE_SHARED_CACHE=0 still wins.
if (!nzchar(Sys.getenv("YNOW_CACHE_ROOT", "")) &&
    !identical(Sys.getenv("YNOW_FORCE_SHARED_CACHE"), "0") &&
    !nzchar(Sys.getenv("SHINY_SERVER_VERSION", "")) &&
    !grepl("shinyapps", Sys.getenv("HOSTNAME", ""), ignore.case = TRUE) &&
    !grepl("/srv/connect/apps", tryCatch(getwd(), error = function(e) ""), fixed = TRUE)) {
  Sys.setenv(YNOW_CACHE_ROOT = file.path("/tmp", "ynow_cache"))
}
source("web_crawler.R", local = TRUE, encoding = "UTF-8")
source("tpex_financial.R", local = TRUE, encoding = "UTF-8")
source("industry_standards.R", local = TRUE, encoding = "UTF-8")
source("fundamental_profile.R", local = TRUE, encoding = "UTF-8")
source("statement_industry_inference.R", local = TRUE, encoding = "UTF-8")
source("kpi_module.R", local = TRUE, encoding = "UTF-8")
source("investment_decision_module.R", local = TRUE, encoding = "UTF-8")
source("decision_checklist_module.R", local = TRUE, encoding = "UTF-8")
source("mos_assumptions_module.R", local = TRUE, encoding = "UTF-8")
source("shenanigans_module.R", local = TRUE, encoding = "UTF-8")
source("earnings_quality_module.R", local = TRUE, encoding = "UTF-8")
source("corp_aml_signals.R", local = TRUE, encoding = "UTF-8")
source("ddm_module.R", local = TRUE, encoding = "UTF-8")
source("fcf_projection_module.R", local = TRUE, encoding = "UTF-8")
source("ri_module.R", local = TRUE, encoding = "UTF-8")
source("pb_asset_module.R", local = TRUE, encoding = "UTF-8")
source("relative_multiples_module.R", local = TRUE, encoding = "UTF-8")
source("sotp_module.R", local = TRUE, encoding = "UTF-8")
source("nav_module.R", local = TRUE, encoding = "UTF-8")
source("rebal_freq.R", local = TRUE, encoding = "UTF-8")
source("backtest_module.R", local = TRUE, encoding = "UTF-8")
source("backtest_validation.R", local = TRUE, encoding = "UTF-8")
source("lab_concept_groups.R", local = TRUE, encoding = "UTF-8")
source("macro_bubble_indicators.R", local = TRUE, encoding = "UTF-8")
source("ynow_index.R", local = TRUE, encoding = "UTF-8")
source("htcdi_config.R", local = TRUE, encoding = "UTF-8")
source("htcdi_engine.R", local = TRUE, encoding = "UTF-8")
source("htcdi_module.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_schema.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_engine.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_cost_profit.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_orders.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_order_research.R", local = TRUE, encoding = "UTF-8")
source("seeking_alpha_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_keyword_lexicon.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_keyword_framework.R", local = TRUE, encoding = "UTF-8")
source("supply_chain_order_report.R", local = TRUE, encoding = "UTF-8")
source("fni_ir_allowlist.R", local = TRUE, encoding = "UTF-8")
source("us_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("fugle_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("finmoconf_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("tw_earnings_call.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_catalog.R", local = TRUE, encoding = "UTF-8")
source("earnings_call_transcript_ingest.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_schema.R", local = TRUE, encoding = "UTF-8")
source("financial_document_client.R", local = TRUE, encoding = "UTF-8")
source("financial_llm_client.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_cache.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_normalize.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon_packs.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_lexicon.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_associate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_assoc_matrix.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_aggregate.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_pipeline.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_service.R", local = TRUE, encoding = "UTF-8")
source("financial_narrative_module.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_structure.R", local = TRUE, encoding = "UTF-8")
source("business_breakdown_module.R", local = TRUE, encoding = "UTF-8")
source("macro_last_good.R", local = TRUE, encoding = "UTF-8")
source("macro_market_module.R", local = TRUE, encoding = "UTF-8")
source("asset_transmission_module.R", local = TRUE, encoding = "UTF-8")
source("global_prediction_module.R", local = TRUE, encoding = "UTF-8")
source("lazy_tabs.R", local = TRUE, encoding = "UTF-8")
source("wave2_readiness_shells.R", local = TRUE, encoding = "UTF-8")
source("session_capacity.R", local = TRUE, encoding = "UTF-8")
source("default_config.R", local = TRUE, encoding = "UTF-8")
source("param_audit.R", local = TRUE, encoding = "UTF-8")
source("explainability.R", local = TRUE, encoding = "UTF-8")
source("lock_catalog_shared.R", local = TRUE, encoding = "UTF-8")
source("membership_locks.R", local = TRUE, encoding = "UTF-8")
source("auth_account.R", local = TRUE, encoding = "UTF-8")
source("auth_db.R", local = TRUE, encoding = "UTF-8")
source("auth_oauth.R", local = TRUE, encoding = "UTF-8")
source("points_wallet.R", local = TRUE, encoding = "UTF-8")
source("user_prefs.R", local = TRUE, encoding = "UTF-8")
source("access_locks.R", local = TRUE, encoding = "UTF-8")
source("maintenance_mode.R", local = TRUE, encoding = "UTF-8")
source("admin_ops_audit.R", local = TRUE, encoding = "UTF-8")
source("inspiration_gallery.R", local = TRUE, encoding = "UTF-8")
source("market_cache.R", local = TRUE, encoding = "UTF-8")
source("news_sentiment.R", local = TRUE, encoding = "UTF-8")
# Postgres schema / seed used to run synchronously here and blocked Listen on
# shinyapps cold start (network round-trips before the worker could accept
# SockJS). Defer via shinyApp(onStart=...) → .ynow_arm_postgres_boot(), same
# pattern as deferred Python. Per-request ensure_schema() paths still self-heal.
.ynow_postgres_boot_armed <- FALSE
.ynow_postgres_boot_done <- FALSE
.ynow_boot_postgres_schema <- function() {
  if (isTRUE(.ynow_postgres_boot_done)) return(invisible(TRUE))
  if (!(exists("ynow_db_ready", mode = "function") && isTRUE(ynow_db_ready()))) {
    return(invisible(FALSE))
  }
  ok <- tryCatch({
    ynow_db_ensure_schema()
    if (exists("ynow_points_ensure_schema", mode = "function")) {
      ynow_points_ensure_schema()
    }
    if (exists("ynow_access_ensure_schema", mode = "function")) {
      ynow_access_ensure_schema()
    }
    if (exists("ynow_maintenance_ensure_schema", mode = "function")) {
      ynow_maintenance_ensure_schema()
    }
    if (exists("ynow_admin_ops_ensure_schema", mode = "function")) {
      ynow_admin_ops_ensure_schema()
    }
    if (exists("ynow_market_cache_ensure_schema", mode = "function")) {
      ynow_market_cache_ensure_schema()
    }
    if (exists("ynow_db_seed_admin_from_env", mode = "function")) {
      ynow_db_seed_admin_from_env()
    }
    TRUE
  }, error = function(e) {
    warning("Postgres auth bootstrap: ", conditionMessage(e), call. = FALSE)
    FALSE
  })
  .ynow_postgres_boot_done <<- isTRUE(ok)
  invisible(isTRUE(ok))
}
.ynow_arm_postgres_boot <- function() {
  .ynow_postgres_boot_armed <<- TRUE
  # Yield so httpuv can accept the first SockJS connect before schema DDL.
  run <- function() {
    if (!isTRUE(.ynow_postgres_boot_armed)) return(invisible(FALSE))
    .ynow_boot_postgres_schema()
  }
  if (requireNamespace("later", quietly = TRUE)) {
    later::later(run, delay = 0)
  } else {
    run()
  }
  invisible(TRUE)
}
source("corp_events.R", local = TRUE, encoding = "UTF-8")
source("ownership_structure.R", local = TRUE, encoding = "UTF-8")
source("tw_annual_report_orders.R", local = TRUE, encoding = "UTF-8")
source("lab_industry_method.R", local = TRUE, encoding = "UTF-8")
source("query_conditions_module.R", local = TRUE, encoding = "UTF-8")
source("beta_grouping_module.R", local = TRUE, encoding = "UTF-8")
source("lab_clustering.R", local = TRUE, encoding = "UTF-8")
source("async_jobs.R", local = TRUE, encoding = "UTF-8")
tryCatch(.ynow_async_init(), error = function(e) NULL)
# Quarantine (C-DEAD-02): debug_lab.R is local-only — not sourced by global.R / app.R,
# and excluded from shinyapps deploy via .rscignore. Keep for interactive probes:
#   Sys.setenv(YNOW_DEBUG = "1"); source("debug_lab.R")
# Do not delete without confirming no human local workflow.
