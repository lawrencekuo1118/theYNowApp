#!/usr/bin/env Rscript
# Industry-chain mcap-weighted upside: all chains + snapshot + Refresh ranking UI
# Run: cd app_28.0/tests && Rscript test_lab_ind_mcap_chain_rank.R

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- if (length(file_arg) == 1L && nzchar(file_arg)) {
  dirname(normalizePath(file_arg))
} else {
  getwd()
}
app_dir <- normalizePath(file.path(test_dir, ".."), mustWork = TRUE)
setwd(app_dir)

fail <- 0L
pass <- 0L
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
    pass <<- pass + 1L
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

source(file.path(app_dir, "ui_locale.R"), local = FALSE)
# Minimal deps for industry_chain_id / picker
if (file.exists(file.path(app_dir, "industry_standards.R"))) {
  source(file.path(app_dir, "industry_standards.R"), local = FALSE)
}
# lab_* helpers (source file pieces via lab_industry_method if loadable)
src_lab <- file.path(app_dir, "lab_industry_method.R")
# lab_industry_method.R expects %||% and peers — load soft helpers from setup if present
if (file.exists(file.path(app_dir, "setup.R"))) {
  tryCatch(source(file.path(app_dir, "setup.R"), local = FALSE), error = function(e) NULL)
}
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}
if (!exists("normalize_ui_locale", mode = "function")) {
  normalize_ui_locale <- function(x) {
    x <- as.character(x %||% "zh-TW")[1]
    if (identical(x, "en") || startsWith(tolower(x), "en")) "en" else "zh-TW"
  }
}
if (!exists("normalize_market_mode", mode = "function")) {
  normalize_market_mode <- function(x) {
    x <- toupper(trimws(as.character(x %||% "US")[1]))
    if (x %in% c("TW", "TWN", "TAIWAN")) "TW" else "US"
  }
}
if (!exists("lab_leaderboard_pool", mode = "function")) {
  source(src_lab, local = FALSE)
}

keys <- c(
  "lab_im_ind_mcap_title", "lab_im_ind_mcap_badge", "lab_im_ind_mcap_help",
  "lab_im_ind_mcap_waiting", "lab_im_ind_mcap_empty", "lab_im_ind_mcap_status",
  "lab_im_ind_mcap_status_snap", "lab_im_ind_mcap_status_no_upside",
  "lab_im_ind_mcap_snap_at",
  "btn_lab_im_refresh_ind_mcap", "lab_im_refresh_ind_mcap_title",
  "lab_im_ind_mcap_refresh_done", "lab_im_ind_mcap_refresh_busy",
  "lab_im_ind_mcap_refresh_kept_prior", "lab_im_ind_mcap_refresh_no_upside",
  "lab_im_ind_mcap_treemap_legend", "lab_im_ind_mcap_treemap_empty",
  "lab_im_ind_mcap_treemap_no_upside",
  "lab_im_ind_mcap_treemap_hover_chain", "lab_im_ind_mcap_treemap_hover_upside",
  "lab_im_ind_mcap_treemap_hover_mcap", "lab_im_ind_mcap_treemap_hover_n",
  "lab_im_ind_mcap_treemap_colorbar"
)
for (k in keys) {
  check(paste("en key", k), k %in% names(.UI_STRINGS$en) && nzchar(ui_str(k, "en")))
  check(paste("zh-TW key", k), k %in% names(.UI_STRINGS$`zh-TW`) && nzchar(ui_str(k, "zh-TW")))
}
check("badge zh 預設排名", identical(ui_str("lab_im_ind_mcap_badge", "zh-TW"), "預設排名"))
check("badge en Default ranking", identical(ui_str("lab_im_ind_mcap_badge", "en"), "Default ranking"))
check("btn zh 更新排名", identical(ui_str("btn_lab_im_refresh_ind_mcap", "zh-TW"), "更新排名"))
check("btn en Refresh ranking", identical(ui_str("btn_lab_im_refresh_ind_mcap", "en"), "Refresh ranking"))
check("zh no simplified 默认", !grepl("默认", ui_str("lab_im_ind_mcap_badge", "zh-TW"), fixed = TRUE))

if (!exists("ynow_test_ui_sources", mode = "function")) {
  source(file.path(app_dir, "tests", "ynow_test_sources.R"), local = FALSE)
}
ui <- ynow_test_ui_sources(app_dir)$shipped
srv <- paste(readLines(file.path(app_dir, "ynow_server.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

check("UI title-row class", grepl("ynow-lab-im-ind-mcap-title-row", ui, fixed = TRUE))
check("UI refresh button id", grepl("lab_im_refresh_ind_mcap", ui, fixed = TRUE))
check("UI refresh label id", grepl("ynow_lab_im_refresh_ind_mcap_label", ui, fixed = TRUE))
check("UI CSS for refresh-ind-mcap", grepl("ynow-lab-im-refresh-ind-mcap", ui, fixed = TRUE))
check("UI treemap plotly output", grepl('plotlyOutput\\(\"lab_im_ind_mcap_treemap\"', ui))
check("UI treemap above table", {
  i_tm <- regexpr("lab_im_ind_mcap_treemap", ui, fixed = TRUE)[1]
  i_tb <- regexpr("lab_im_ind_mcap_table", ui, fixed = TRUE)[1]
  i_tm > 0 && i_tb > 0 && i_tm < i_tb
})
check("UI treemap legend id", grepl("ynow_lab_im_ind_mcap_treemap_legend", ui, fixed = TRUE))
check("applyUiLocale wires treemap legend",
      grepl("ynow_lab_im_ind_mcap_treemap_legend", ui, fixed = TRUE) &&
        grepl("lab_im_ind_mcap_treemap_legend", ui, fixed = TRUE))
check("server renders treemap", grepl("lab_im_ind_mcap_treemap", srv, fixed = TRUE) &&
        grepl("lab_ind_mcap_treemap_plotly", srv, fixed = TRUE))
check("zh treemap legend 漲紅", grepl("台股漲紅", ui_str("lab_im_ind_mcap_treemap_legend", "zh-TW"), fixed = TRUE))
check("en treemap legend green up", grepl("green up", ui_str("lab_im_ind_mcap_treemap_legend", "en"), fixed = TRUE))
check("treemap colorscale TW ends red", {
  cs <- lab_ind_mcap_treemap_colorscale("TW")
  identical(tolower(cs[[length(cs)]][[2]]), "#c0392b")
})
check("treemap colorscale US ends green", {
  cs <- lab_ind_mcap_treemap_colorscale("US")
  identical(tolower(cs[[length(cs)]][[2]]), "#1e7a46")
})
check("treemap colorscale blue_red ends blue", {
  cs <- lab_ind_mcap_treemap_colorscale("US", gain_scheme = "blue_red")
  identical(tolower(cs[[length(cs)]][[2]]), "#0c5484")
})
check("treemap prepare includes all snap chains", {
  snap <- data.frame(
    chain_id = c("半導體", "金融", "科技"),
    wavg_cagr = c(5, -2, 1),
    total_mcap = c(1e12, 2e12, 3e12),
    n_names = c(10L, 20L, 30L),
    stringsAsFactors = FALSE
  )
  df <- lab_ind_mcap_prepare_treemap_df(snap, locale = "zh-TW")
  all(c("半導體", "金融", "科技") %in% df$chain_id) && nrow(df) >= 3L
})
check("treemap plotly builds", {
  snap <- data.frame(
    chain_id = c("半導體", "金融"),
    wavg_cagr = c(8, -3),
    total_mcap = c(5e12, 2e12),
    n_names = c(12L, 40L),
    stringsAsFactors = FALSE
  )
  p <- lab_ind_mcap_treemap_plotly(snap, market = "TW", locale = "zh-TW")
  inherits(p, "plotly")
})
check("treemap label font |upside| scale", {
  # Default range 10–26 over abs_max=20: 0→10, 10→18, ≥20→26; sign ignored.
  sz <- lab_ind_mcap_treemap_label_font_sizes(
    c(0, 10, 20, 40, NA, -10, -20),
    abs_max = 20
  )
  expect <- c(10, 18, 26, 26, 10, 18, 26)
  is.numeric(sz) && is.null(names(sz)) && length(sz) == 7L &&
    all(abs(sz - expect) < 1e-9)
})
check("treemap font scale ignores cell/mcap size", {
  # Same |wavg|, wildly different total_mcap → identical type size.
  w <- c(12, -12, 12)
  sz <- lab_ind_mcap_treemap_label_font_sizes(w, abs_max = 20)
  length(unique(round(sz, 9))) == 1L &&
    abs(sz[1] - (10 + (26 - 10) * (12 / 20))) < 1e-9
})
check("treemap plotly textfont size follows |upside|", {
  snap <- data.frame(
    chain_id = c("半導體", "金融"),
    wavg_cagr = c(2, 18),
    # Tiny mcap on the high-|upside| chain — size must still be larger.
    total_mcap = c(5e12, 1e9),
    n_names = c(12L, 40L),
    stringsAsFactors = FALSE
  )
  df <- lab_ind_mcap_prepare_treemap_df(snap, locale = "zh-TW")
  p <- lab_ind_mcap_treemap_plotly(snap, market = "TW", locale = "zh-TW")
  built <- tryCatch(plotly::plotly_build(p), error = function(e) p)
  raw <- built$x$data[[1]]$textfont$size
  if (is.null(raw)) raw <- p$x$data[[1]]$textfont$size
  sizes <- suppressWarnings(as.numeric(unlist(raw, use.names = FALSE)))
  ids <- as.character(unlist(built$x$data[[1]]$ids, use.names = FALSE))
  if (!length(ids)) ids <- as.character(unlist(p$x$data[[1]]$ids, use.names = FALSE))
  i_lo <- match("半導體", ids)
  i_hi <- match("金融", ids)
  length(sizes) == nrow(df) && length(sizes) == length(ids) &&
    !is.na(i_lo) && !is.na(i_hi) && sizes[i_hi] > sizes[i_lo]
})
check("treemap insidetextfont size mirrors |upside| array", {
  snap <- data.frame(
    chain_id = c("半導體", "金融"),
    wavg_cagr = c(2, 18),
    total_mcap = c(5e12, 1e9),
    n_names = c(12L, 40L),
    stringsAsFactors = FALSE
  )
  p <- lab_ind_mcap_treemap_plotly(snap, market = "TW", locale = "zh-TW")
  built <- tryCatch(plotly::plotly_build(p), error = function(e) p)
  tf <- built$x$data[[1]]$textfont$size
  if (is.null(tf)) tf <- p$x$data[[1]]$textfont$size
  itf <- built$x$data[[1]]$insidetextfont$size
  if (is.null(itf)) itf <- p$x$data[[1]]$insidetextfont$size
  a <- suppressWarnings(as.numeric(unlist(tf, use.names = FALSE)))
  b <- suppressWarnings(as.numeric(unlist(itf, use.names = FALSE)))
  length(a) >= 2L && length(a) == length(b) && all(abs(a - b) < 1e-9)
})
check("treemap omits uniformtext (would force identical size)", {
  # Plotly layout.uniformtext mode "show"/"hide" makes every label the same
  # size — that cancelled |upside| textfont.size on live v28.08+.
  snap <- data.frame(
    chain_id = c("半導體", "金融"),
    wavg_cagr = c(8, -3),
    total_mcap = c(5e12, 2e12),
    n_names = c(12L, 40L),
    stringsAsFactors = FALSE
  )
  p <- lab_ind_mcap_treemap_plotly(snap, market = "TW", locale = "zh-TW")
  built <- tryCatch(plotly::plotly_build(p), error = function(e) p)
  ut <- built$x$layout$uniformtext
  if (is.null(ut)) ut <- p$x$layout$uniformtext
  is.null(ut) || is.null(ut$mode) || identical(ut$mode, FALSE) ||
    identical(as.character(ut$mode), "FALSE") ||
    identical(tolower(as.character(ut$mode)[1]), "false")
})
check("treemap onRender forces font-size + strips scale + unclip", {
  js <- lab_ind_mcap_treemap_unclip_js()
  grepl("applyIndMcapTreemapFonts", js, fixed = TRUE) &&
    grepl("fontSize", js, fixed = TRUE) &&
    grepl("setAttribute('font-size'", js, fixed = TRUE) &&
    grepl("stripScaleTransform", js, fixed = TRUE) &&
    grepl("<br", js, fixed = TRUE) &&
    grepl("setTimeout", js, fixed = TRUE) &&
    grepl("removeAttribute('clip-path')", js, fixed = TRUE) &&
    grepl("plotly_afterplot", js, fixed = TRUE) &&
    grepl("overflow = 'visible'", js, fixed = TRUE)
})
check("treemap plotly widget wires font-force onRender", {
  snap <- data.frame(
    chain_id = "半導體",
    wavg_cagr = 25,
    total_mcap = 1e9,
    n_names = 2L,
    stringsAsFactors = FALSE
  )
  p <- lab_ind_mcap_treemap_plotly(snap, market = "US", locale = "en")
  js_blob <- paste(unlist(p$jsHooks$render), collapse = "\n")
  grepl("applyIndMcapTreemapFonts", js_blob, fixed = TRUE) &&
    grepl("font-size", js_blob, fixed = TRUE) &&
    grepl("scale", js_blob, fixed = TRUE) &&
    grepl("clip-path", js_blob, fixed = TRUE)
})
check("UI treemap CSS overflow-visible (no clip)", {
  # Prefer fixed substring matches — wrap block sets overflow:visible !important.
  grepl(".ynow-lab-im-ind-mcap-treemap-wrap {", ui, fixed = TRUE) &&
    grepl("overflow: visible !important;", ui, fixed = TRUE) &&
    grepl("g.slicetext,", ui, fixed = TRUE) &&
    grepl("text-overflow: clip !important;", ui, fixed = TRUE)
})
check("treemap legend mentions |upside| type scale (en)", {
  en <- ui_str("lab_im_ind_mcap_treemap_legend", "en")
  grepl("|upside|", en, fixed = TRUE) &&
    grepl("independent of block area", en, fixed = TRUE)
})
check("treemap legend mentions 字級／絕對值 (zh-TW)", {
  zh <- ui_str("lab_im_ind_mcap_treemap_legend", "zh-TW")
  grepl("字級", zh, fixed = TRUE) &&
    grepl("絕對值", zh, fixed = TRUE) &&
    grepl("區塊面積無關", zh, fixed = TRUE) &&
    !grepl("请", zh, fixed = TRUE)
})
check("Refresh ranking button forces white text vs bluechip btn-default", {
  # Theme .btn-default sets deep blue text; refresh button must win with white.
  grepl(
    paste0(
      "btn.btn-default.ynow-lab-im-refresh-ind-mcap",
      ".*",
      "color: #fff !important"
    ),
    ui
  ) && grepl(
    paste0(
      "ynow-lab-im-refresh-ind-mcap #ynow_lab_im_refresh_ind_mcap_label",
      ".*",
      "color: #fff !important"
    ),
    ui
  )
})
check("applyUiLocale wires refresh label",
      grepl("ynow_lab_im_refresh_ind_mcap_label", ui, fixed = TRUE) &&
        grepl("btn_lab_im_refresh_ind_mcap", ui, fixed = TRUE))

check("server formats snapshot table", grepl("lab_format_ind_mcap_chain_table", srv, fixed = TRUE))
check("server has snapshot reactive", grepl("lab_im_ind_mcap_snap", srv, fixed = TRUE))
check("server refresh observeEvent", grepl("observeEvent\\(input\\$lab_im_refresh_ind_mcap", srv))
check("server has independent ind-mcap job", grepl("lab_im_run_ind_mcap_job", srv, fixed = TRUE))
check("server start helper ignores page filters", grepl("\\.lab_im_start_ind_mcap_job", srv) &&
        grepl("ignore page boards / industry / methods filters", srv, fixed = TRUE) &&
        grepl("catlg = NULL", srv, fixed = TRUE) &&
        grepl("per_chain = 2L", srv, fixed = TRUE))
# Full-market boards live in the job when catlg is NULL (off session thread).
check("ind-mcap job builds catalog for NULL catlg", {
  lab_src <- paste(
    readLines(file.path(app_dir, "lab_im_ind_mcap.R"), warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
  grepl("is.null\\(catlg\\)", lab_src) &&
    grepl("boards = c(\"TWSE\", \"TPEX\")", lab_src, fixed = TRUE) &&
    grepl("lab_build_industry_method_catalog", lab_src, fixed = TRUE)
})
check("server auto-start re-arms on market_mode switch", {
  grepl("list(input$sidebar_tabs, lazy_mount_nonce(), market_mode())", srv, fixed = TRUE) &&
    grepl("lab_im_ind_mcap_auto_armed(FALSE)", srv, fixed = TRUE) &&
    grepl("reason = \"tab_or_market\"", srv, fixed = TRUE)
})
check("server board is snapshot-only", {
  board_fn <- sub("(?s).*\\.lab_im_ind_mcap_board <- reactive\\(\\{", "", srv, perl = TRUE)
  # Trim at the market_mode reload observer that follows the board reactive.
  board_fn <- sub(
    "(?s)\\}\\)\\s*\n\\s*# Reload the default snapshot.*",
    "",
    board_fn,
    perl = TRUE
  )
  # Fallback if comment wording drifts: cut at next observeEvent(market_mode.
  if (nchar(board_fn) > 4000L) {
    board_fn <- sub("(?s)\\}\\)\\s*\n\\s*observeEvent\\(market_mode\\(\\).*", "", board_fn, perl = TRUE)
  }
  grepl("Snapshot-only board", board_fn, fixed = TRUE) &&
    grepl("lab_im_ind_mcap_snap()", board_fn, fixed = TRUE) &&
    !grepl("lab_im_scores()", board_fn, fixed = TRUE) &&
    !grepl("Live recompute when session has scores", srv, fixed = TRUE)
})
check("server does not persist from Search scores",
      !grepl("\\.lab_im_persist_ind_mcap_from_scores", srv, fixed = TRUE))
check("lab_im_run_ind_mcap_job defined in lab", {
  # C-STRUCT-03: ind-mcap job defined in lab_im_ind_mcap.R (sourced by facade).
  lab_src <- paste(
    c(
      readLines(file.path(app_dir, "lab_im_ind_mcap.R"), warn = FALSE, encoding = "UTF-8"),
      readLines(src_lab, warn = FALSE, encoding = "UTF-8")
    ),
    collapse = "\n"
  )
  grepl("lab_im_run_ind_mcap_job\\s*<-\\s*function", lab_src)
})
# Smoke: empty catalog returns structured failure (no Yahoo)
if (exists("lab_im_run_ind_mcap_job", mode = "function")) {
  empty_job <- lab_im_run_ind_mcap_job(
    data.frame(), market_mode = "US", locale = "en", per_chain = 2L
  )
  check("ind-mcap job empty catalog fails cleanly",
        is.list(empty_job) && identical(empty_job$ok, FALSE) &&
          identical(as.character(empty_job$reason)[1], "empty_catalog"))
}

# Functional: all chains included + sorted
.mk <- function(tk, key, lab, cagr, mcap) {
  data.frame(
    ticker = tk,
    industry_key = key,
    industry_label = lab,
    method_used = "DCF",
    primary = "dcf",
    upside_cagr_pct = cagr,
    upside_total_pct = cagr * 3,
    f_score = 8,
    earnings_quality_pass = TRUE,
    fs_alert_count = 0L,
    market_cap = mcap,
    company_name = tk,
    stringsAsFactors = FALSE
  )
}
df <- rbind(
  .mk("A1", "sc.IC_Design", "半導體｜IC 設計", 40, 100),
  .mk("A2", "sc.Foundry", "半導體｜晶圓代工", 20, 50),
  .mk("B1", "fn.Banking", "金融｜銀行", 60, 80),
  .mk("C1", "tech.Software", "科技｜軟體", 10, 200)
)

built <- lab_industry_chain_mcap_upside_leaderboard(
  df, eq_only = FALSE, gate_only = FALSE, no_alert = FALSE,
  locale = "zh-TW", include_all_chains = TRUE
)
agg <- built$aggregate
tbl <- built$table
picker_ids <- unname(lab_industry_chain_picker_choices("zh-TW"))
n_picker <- length(picker_ids)
n_rank <- sum(!vapply(picker_ids, lab_ind_mcap_is_unmapped_chain, logical(1)))
check("agg includes all mapped picker chains", nrow(agg) == n_rank)
check("agg excludes Unmapped", !"未對應" %in% agg$chain_id)
check("半導體 in agg", "半導體" %in% agg$chain_id)
check("金融 in agg", "金融" %in% agg$chain_id)
# Semi wavg = (100*40+50*20)/150 = 33.333; Bank = 60 → Bank first among finite
finite <- agg[is.finite(agg$wavg_cagr), , drop = FALSE]
check("sorted finite first is 金融", identical(finite$chain_id[[1]], "金融"))
check("table has 產業鏈 col", "產業鏈" %in% names(tbl))
check("table nrow = mapped chains", nrow(tbl) == n_rank)
check("table ranks 1..n", identical(as.integer(tbl$排名), seq_len(nrow(tbl))))
check("table labels exclude Unmapped",
      !any(grepl("^Unmapped$|^未對應$", as.character(tbl[["產業鏈"]]), perl = TRUE)))

# Explicit Unmapped rows in input must not create a rank row
df_u <- rbind(
  df,
  .mk("U1", LAB_UNMAPPED_KEY, "未對應產業｜雜項", 99, 999)
)
built_u <- lab_industry_chain_mcap_upside_leaderboard(
  df_u, locale = "zh-TW", include_all_chains = TRUE
)
check("unmapped ticker does not add Unmapped chain",
      !"未對應" %in% built_u$aggregate$chain_id)

# 總市值 = full universe (extra names not in eval sample still count)
uni_only <- rbind(
  df[, c("ticker", "industry_key", "market_cap")],
  data.frame(
    ticker = c("A3", "A4"),
    industry_key = c("sc.Memory", "sc.IC_Design"),
    market_cap = c(1000, 500),
    stringsAsFactors = FALSE
  )
)
built2 <- lab_industry_chain_mcap_upside_leaderboard(
  df, locale = "zh-TW", include_all_chains = TRUE, universe_df = uni_only
)
semi <- built2$aggregate[built2$aggregate$chain_id == "半導體", , drop = FALSE]
check("semi total_mcap uses full universe", nrow(semi) == 1L &&
        isTRUE(all.equal(semi$total_mcap[[1]], 100 + 50 + 1000 + 500)))
check("semi n_names uses full universe", nrow(semi) == 1L &&
        identical(as.integer(semi$n_names[[1]]), 4L))
check("semi wavg still from eval sample only",
      nrow(semi) == 1L &&
        isTRUE(all.equal(semi$wavg_cagr[[1]], (100 * 40 + 50 * 20) / 150)))

check("format drops Unmapped even if present in frame", {
  bad <- data.frame(
    chain_id = c("半導體", "未對應", "金融"),
    wavg_cagr = c(10, 50, 20),
    total_mcap = c(1e9, 1e9, 1e9),
    n_names = c(1L, 1L, 1L),
    stringsAsFactors = FALSE
  )
  ft <- lab_format_ind_mcap_chain_table(bad, "zh-TW")
  identical(nrow(ft), 2L) && !"未對應" %in% as.character(ft[["產業鏈"]])
})

# Snapshot round-trip
td <- tempfile("ind_mcap_snap_")
dir.create(td)
options(ynow.ind_mcap_chain_snapshot = file.path(td, "snap_US.csv"))
# clear cache
if (exists(".lab_ind_mcap_chain_cache", inherits = TRUE)) {
  rm(list = ls(envir = .lab_ind_mcap_chain_cache), envir = .lab_ind_mcap_chain_cache)
}
res <- lab_build_ind_mcap_chain_snapshot(
  df, market = "US", eq_only = FALSE, gate_only = FALSE, no_alert = FALSE,
  locale = "zh-TW", snapshot_at = "2026-10-12T00:00:00Z"
)
check("snapshot saved path", is.character(res$path) && file.exists(res$path))
check("snapshot nrow mapped chains", nrow(res$snapshot) == n_rank)
check("snapshot excludes Unmapped", !"未對應" %in% res$snapshot$chain_id)
loaded <- lab_load_ind_mcap_chain_snapshot("US", force = TRUE)
check("load snapshot nrow", nrow(loaded) == n_rank)
check("load snapshot_at attr",
      identical(as.character(attr(loaded, "snapshot_at")), "2026-10-12T00:00:00Z") ||
        identical(as.character(loaded$snapshot_at[[1]]), "2026-10-12T00:00:00Z"))
fmt <- lab_format_ind_mcap_chain_table(loaded, "en")
check("en col Industry chain", "Industry chain" %in% names(fmt))

# Bundled default present after build script (optional)
bundled <- file.path(app_dir, "data", "ind_mcap_chain_rank_snapshot_US.csv")
if (file.exists(bundled)) {
  options(ynow.ind_mcap_chain_snapshot = NULL)
  if (exists(".lab_ind_mcap_chain_cache", inherits = TRUE)) {
    rm(list = ls(envir = .lab_ind_mcap_chain_cache), envir = .lab_ind_mcap_chain_cache)
  }
  b <- lab_load_ind_mcap_chain_snapshot("US", force = TRUE)
  check("bundled snapshot non-empty", is.data.frame(b) && nrow(b) >= 14L)
  check("bundled snapshot excludes Unmapped", !"未對應" %in% b$chain_id)
  check("bundled US snapshot has upside", lab_ind_mcap_snap_has_upside(b))
  check("bundled US Names exceed the 2-name valuation sample", {
    # Upside (wavg) stays the sample; 總市值／檔數 come from the offline universe.
    isTRUE(max(as.integer(b$n_names), na.rm = TRUE) > 2L) &&
      any(is.finite(b$wavg_cagr))
  })
} else {
  cat("INFO bundled ind_mcap_chain_rank_snapshot_US.csv not yet present\n")
}

# Bundled TW snapshot may be mcap/names-only placeholder (all-NA wavg) until a
# live refresh / offline rebuild with valuation samples.
bundled_tw <- file.path(app_dir, "data", "ind_mcap_chain_rank_snapshot_TW.csv")
if (file.exists(bundled_tw)) {
  options(ynow.ind_mcap_chain_snapshot = NULL)
  if (exists(".lab_ind_mcap_chain_cache", inherits = TRUE)) {
    rm(list = ls(envir = .lab_ind_mcap_chain_cache), envir = .lab_ind_mcap_chain_cache)
  }
  btw <- lab_load_ind_mcap_chain_snapshot("TW", force = TRUE)
  check("bundled TW snapshot non-empty", is.data.frame(btw) && nrow(btw) >= 14L)
  check("bundled TW snapshot excludes Unmapped", !"未對應" %in% btw$chain_id)
  check("bundled TW all-NA upside uses treemap empty-state", {
    # Soft: if a later rebuild ships finite upside, skip the empty-state assert.
    if (lab_ind_mcap_snap_has_upside(btw)) {
      TRUE
    } else {
      p <- lab_ind_mcap_treemap_plotly(btw, market = "TW", locale = "zh-TW")
      built_p <- tryCatch(plotly::plotly_build(p), error = function(e) p)
      ann <- built_p$x$layout$annotations
      if (is.null(ann)) ann <- p$x$layout$annotations
      txt <- paste(
        vapply(ann, function(a) as.character(a$text %||% ""), character(1)),
        collapse = " "
      )
      grepl("尚無市值加權|估值漲幅|更新排名", txt)
    }
  })
} else {
  cat("INFO bundled ind_mcap_chain_rank_snapshot_TW.csv not yet present\n")
}

check("overlay replaces mcap and names and keeps upside", {
  snap <- data.frame(
    chain_id = "半導體",
    wavg_cagr = 8.3,
    total_mcap = 1,
    n_names = 2L,
    stringsAsFactors = FALSE
  )
  tot <- data.frame(
    chain_id = "半導體",
    total_mcap = 9e12,
    n_names = 400L,
    stringsAsFactors = FALSE
  )
  out <- lab_ind_mcap_overlay_chain_totals(snap, tot)
  identical(as.integer(out$n_names[[1]]), 400L) &&
    identical(out$wavg_cagr[[1]], 8.3) &&
    identical(out$total_mcap[[1]], 9e12) &&
    identical(attr(out, "universe_totals"), "overlay")
})
check("has_upside helper true/false", {
  ok_true <- lab_ind_mcap_snap_has_upside(data.frame(
    chain_id = "半導體", wavg_cagr = 5, total_mcap = 1e12, n_names = 2L
  ))
  ok_false <- !lab_ind_mcap_snap_has_upside(data.frame(
    chain_id = "半導體", wavg_cagr = NA_real_, total_mcap = 1e12, n_names = 2L
  ))
  ok_empty <- !lab_ind_mcap_snap_has_upside(lab_ind_mcap_chain_snapshot_empty())
  isTRUE(ok_true) && isTRUE(ok_false) && isTRUE(ok_empty)
})
check("treemap empty-state when all upside NA", {
  snap <- data.frame(
    chain_id = c("半導體", "金融"),
    wavg_cagr = c(NA_real_, NA_real_),
    total_mcap = c(5e12, 2e12),
    n_names = c(12L, 40L),
    stringsAsFactors = FALSE
  )
  p <- lab_ind_mcap_treemap_plotly(snap, market = "TW", locale = "en")
  built <- tryCatch(plotly::plotly_build(p), error = function(e) p)
  ann <- built$x$layout$annotations
  if (is.null(ann)) ann <- p$x$layout$annotations
  txt <- paste(vapply(ann, function(a) as.character(a$text %||% ""), character(1)), collapse = " ")
  # Must not be a colored treemap trace with "-" cells.
  no_treemap_trace <- is.null(built$x$data) || length(built$x$data) < 1L ||
    !identical(as.character(built$x$data[[1]]$type %||% ""), "treemap")
  grepl("No mcap-weighted annualized upside", txt, fixed = TRUE) && isTRUE(no_treemap_trace)
})

# Legacy block test expectations still roughly hold
check("help mentions 全部產業鏈", grepl("全部產業鏈", ui_str("lab_im_ind_mcap_help", "zh-TW"), fixed = TRUE))
check("help mentions full universe total mcap (en)",
      grepl("full universe", ui_str("lab_im_ind_mcap_help", "en"), fixed = TRUE))
check("help mentions 全宇宙 (zh-TW)",
      grepl("全宇宙", ui_str("lab_im_ind_mcap_help", "zh-TW"), fixed = TRUE))
check("help mentions Refresh ranking", grepl("Refresh ranking", ui_str("lab_im_ind_mcap_help", "en"), fixed = TRUE))
check("help mentions Stock Prospecting auto-start (en)",
      grepl("Opening Stock Prospecting", ui_str("lab_im_ind_mcap_help", "en"), fixed = TRUE))
check("help mentions tab auto-start (zh-TW)",
      grepl("開啟時先顯示預設快照", ui_str("lab_im_ind_mcap_help", "zh-TW"), fixed = TRUE) &&
        grepl("背景重算全部產業鏈", ui_str("lab_im_ind_mcap_help", "zh-TW"), fixed = TRUE))

cat("\nPASS ", pass, "  FAIL ", fail, "\n", sep = "")
if (fail > 0L) quit(status = 1L)
cat("ALL PASS\n")
