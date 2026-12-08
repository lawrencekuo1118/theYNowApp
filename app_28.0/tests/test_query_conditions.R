#!/usr/bin/env Rscript
# QueryConditions module: catalog, bridge, assert helper, UI wiring.
# Run: cd app_28.0/tests && Rscript test_query_conditions.R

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
check <- function(label, cond) {
  if (isTRUE(cond)) {
    cat("OK ", label, "\n", sep = "")
  } else {
    cat("FAIL ", label, "\n", sep = "")
    fail <<- fail + 1L
  }
}

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

Sys.setenv(YNOW_DEBUG_SKIP_PY = "1")
source(file.path(app_dir, "ui_locale.R"), local = FALSE)
source(file.path(app_dir, "setup.R"), local = FALSE)
source(file.path(app_dir, "industry_standards.R"), local = FALSE)
source(file.path(app_dir, "lab_industry_method.R"), local = FALSE)
source(file.path(app_dir, "query_conditions_module.R"), local = FALSE)
# APP_DEFAULTS may be absent in offline unit tests; catalog falls back.
if (!exists("APP_DEFAULTS")) {
  APP_DEFAULTS <<- list(lab_im_methods = c("nav", "pb", "dcf", "ddm", "ri"))
}

check("ynq_lab_catalog validates", {
  cat0 <- ynq_lab_catalog(c("nav", "dcf", "ddm", "ri", "pb"))
  isTRUE(ynq_validate_catalog(cat0))
})

check("production ids match LAB_METHOD taxonomy", {
  cat0 <- ynq_lab_catalog()
  abs_ids <- cat0$id[cat0$legacy_group == "absolute"]
  rel_ids <- cat0$id[cat0$legacy_group == "relative"]
  identical(sort(abs_ids), sort(LAB_METHOD_ABS_KEYS)) &&
    identical(sort(rel_ids), sort(LAB_METHOD_REL_KEYS))
})

check("Justified P/B is justified ui_group but absolute legacy", {
  cat0 <- ynq_lab_catalog()
  row <- cat0[cat0$id == "pb", , drop = FALSE]
  nrow(row) == 1L &&
    identical(as.character(row$ui_group[[1]]), "justified") &&
    identical(as.character(row$legacy_group[[1]]), "absolute")
})

check("bridge maps __ALL__ chain to all picker chains", {
  p <- list(
    chain = ynq_all,
    subindustry = ynq_all,
    selected_models = c("nav", "dcf"),
    earnings_quality = TRUE,
    piotroski = FALSE,
    no_warning = TRUE,
    include_adr = FALSE
  )
  b <- ynq_filters_to_lab_bridge(p, locale = "en")
  all_ch <- unname(as.character(lab_industry_chain_picker_choices("en")))
  is.list(b) &&
    identical(sort(as.character(b$lab_im_chains)), sort(all_ch)) &&
    identical(sort(as.character(b$lab_im_methods)), sort(c("nav", "dcf"))) &&
    isTRUE(b$lab_im_eq_only) &&
    !isTRUE(b$lab_im_gate_only) &&
    isTRUE(b$lab_im_no_alert) &&
    !isTRUE(b$lab_im_include_adr)
})

check("ynq_chain_select_choices bakes picker chains (not only __ALL__)", {
  ch <- ynq_chain_select_choices("en")
  all_ch <- unname(as.character(lab_industry_chain_picker_choices("en")))
  vals <- unname(as.character(ch))
  labs <- names(ch)
  mapped_labs <- labs[vals != ynq_all & vals != "未對應"]
  length(ch) >= 2L &&
    identical(vals[[1]], ynq_all) &&
    all(all_ch %in% vals) &&
    !any(grepl("[\u4e00-\u9fff]", mapped_labs))
})

check("ynq_lab_industry_tree non-empty", {
  tree <- ynq_lab_industry_tree("en")
  is.data.frame(tree) &&
    nrow(tree) > 0L &&
    all(c("chain", "subindustry") %in% names(tree))
})

check("ynq_assert_same_candidates passes on equal tickers", {
  a <- data.frame(ticker = c("A", "B"), stringsAsFactors = FALSE)
  b <- data.frame(ticker = c("B", "A"), stringsAsFactors = FALSE)
  isTRUE(ynq_assert_same_candidates(a, b, id_column = "ticker"))
})

check("ynq_assert_same_candidates fails on mismatch", {
  a <- data.frame(ticker = c("A"), stringsAsFactors = FALSE)
  b <- data.frame(ticker = c("A", "B"), stringsAsFactors = FALSE)
  out <- tryCatch(
    ynq_assert_same_candidates(a, b, id_column = "ticker"),
    error = function(e) e
  )
  inherits(out, "error")
})

if (!exists("ynow_test_ui_sources", mode = "function")) {
  source(file.path(app_dir, "tests", "ynow_test_sources.R"), local = FALSE)
}
ui <- ynow_test_ui_sources(app_dir)$shipped
srv <- paste(readLines(file.path(app_dir, "ynow_server.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
glb <- paste(readLines(file.path(app_dir, "global.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

check("global sources query_conditions_module.R",
      grepl('source\\("query_conditions_module\\.R"', glb))
check("UI embeds ynq_query_ui lab_ynq",
      grepl('ynq_query_ui\\(\\s*"lab_ynq"', ui) &&
        grepl("embed\\s*=\\s*TRUE", ui) &&
        grepl("locale\\s*=\\s*\\.bc_loc", ui))
check("UI keeps bridge lab_im_methods helper",
      grepl("\\.lab_im_methods_filter_ui\\(APP_DEFAULTS\\$lab_im_methods\\)", ui))
check("UI keeps TW boards outside module",
      grepl('"lab_im_boards"', ui) && grepl("ynow-lab-im-boards", ui, fixed = TRUE))
check("TW boards live in the query title cluster", {
  m <- regexpr(
    "ynow-lab-im-query-title-right[\\s\\S]{0,2500}?ynow-lab-im-boards ynow-tw-only[\\s\\S]{0,1800}?\"lab_im_boards\"",
    ui,
    perl = TRUE
  )
  isTRUE(m > 0L)
})
check("server mounts ynq_query_server",
      grepl('ynq_query_server\\(\\s*"lab_ynq"', srv) &&
        grepl("ynq_filters_to_lab_bridge", srv, fixed = TRUE))
check("server refresh_token wired for lazy Blue Chip remount", {
  grepl("refresh_token\\s*=\\s*reactive", srv) &&
    grepl("lazy_mount_nonce\\(\\)", srv) &&
    grepl("\\.ynow_bluechip_mounted\\(\\)", srv)
})
check("lock JS also targets ynq wrap",
      grepl("lab_ynq-wrap", ui, fixed = TRUE) &&
        grepl("ynowLabImMethodsLock", ui, fixed = TRUE))

check("en locale ynq keys", {
  identical(ui_str("ynq_sec_models", "en"), "Valuation models") &&
    identical(ui_str("ynq_grp_intrinsic", "en"), "Intrinsic value") &&
    identical(ui_str("ynq_help_stats_sum", "en"), "Statistic scope notes") &&
    !grepl("[\u4e00-\u9fff]", ui_str("ynq_sec_pool", "en"))
})
check("zh-TW locale ynq keys (Taiwan wording)", {
  identical(ui_str("ynq_sec_models", "zh-TW"), "估值模型") &&
    identical(ui_str("ynq_grp_justified", "zh-TW"), "理論倍數") &&
    identical(ui_str("ynq_help_stats_sum", "zh-TW"), "統計範圍說明") &&
    !grepl("統計口徑|默认|参数|数据", ui_str("ynq_help_stats_sum", "zh-TW")) &&
    !grepl("統計口徑", ui_str("ynq_help_stats_body", "zh-TW"))
})

mod <- paste(readLines(file.path(app_dir, "query_conditions_module.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
check("module avoids Mainland 統計口徑", !grepl("統計口徑", mod, fixed = TRUE))
check("Lite: pool/models/results marked full-only; quality stays open", {
  grepl("ynq-card ynow-full-only", mod, fixed = TRUE) &&
    grepl("ynq_sec_quality", mod, fixed = TRUE) &&
    grepl('class = "ynq-card"', mod) # quality section without full-only on same card opener path
})

# Valuation models + quality gates: HFV Chart Overlay–style chip buttons.
check("model optgroup uses auto-fit equal-height row grid", {
  grepl(
    "\\.ynq-optgroup \\.shiny-options-group\\{[\\s\\S]*?grid-template-columns:repeat\\(auto-fit,minmax\\(min\\(100%,7\\.5rem\\),1fr\\)\\)",
    mod,
    perl = TRUE
  ) &&
    grepl(
      "\\.ynq-optgroup \\.shiny-options-group\\{[\\s\\S]*?align-items:stretch",
      mod,
      perl = TRUE
    ) &&
    !grepl(
      "\\.ynq-optgroup \\.shiny-options-group\\{display:grid;grid-template-columns:repeat\\(2,",
      mod,
      fixed = FALSE
    )
})
check("model/quality chips hide native checkbox and use pill labels", {
  grepl("border-radius:999px", mod, fixed = TRUE) &&
    grepl("ynq-chip-toggles", mod, fixed = TRUE) &&
    grepl("\\.ynq-optgroup \\.checkbox input\\[type='checkbox'\\]", mod, perl = TRUE) &&
    grepl("\\.ynq-chip-toggles \\.checkbox input\\[type='checkbox'\\]", mod, perl = TRUE) &&
    grepl("opacity:0 !important", mod, fixed = TRUE) &&
    grepl("clip:rect(0,0,0,0)", mod, fixed = TRUE) &&
    grepl("padding:8px 12px !important", mod, fixed = TRUE) &&
    grepl(
      "\\.ynq-optgroup \\.checkbox:has\\(input:checked\\) > label",
      mod,
      perl = TRUE
    ) &&
    grepl(
      "\\.ynq-chip-toggles \\.checkbox:has\\(input:checked\\) > label",
      mod,
      perl = TRUE
    ) &&
    grepl("background:#1a1a1a", mod, fixed = TRUE)
})
check("quality gates wrap in chip-toggles container", {
  grepl("ynq-chip-toggles--quality", mod, fixed = TRUE) &&
    grepl('ns\\("earnings_quality"\\)', mod) &&
    grepl('ns\\("piotroski"\\)', mod) &&
    grepl('ns\\("no_warning"\\)', mod)
})
check("model checkboxGroupInput uses inline chip layout", {
  grepl("inline\\s*=\\s*TRUE", mod) &&
    grepl('paste0\\("models_", group\\)', mod)
})
check("narrow viewport still wraps model checkboxes", {
  grepl(
    "@media\\(max-width:640px\\)\\{[\\s\\S]*?\\.ynq-optgroup \\.shiny-options-group\\{[\\s\\S]*?auto-fit,minmax\\(min\\(100%,6\\.5rem\\)",
    mod,
    perl = TRUE
  ) &&
    grepl(
      "@media\\(max-width:360px\\)\\{[\\s\\S]*?grid-template-columns:minmax\\(0,1fr\\)",
      mod,
      perl = TRUE
    )
})
check("Valuation models still has Intrinsic/Justified/Multiples topics", {
  grepl('group_input\\("intrinsic"\\)', mod) &&
    grepl('group_input\\("justified"\\)', mod) &&
    grepl('group_input\\("multiples"\\)', mod) &&
    grepl("ynq_sec_models", mod, fixed = TRUE)
})

check("ynq_pool_counts stays a list on empty catalog", {
  s <- ynq_pool_counts(NULL)
  is.list(s) && !is.data.frame(s) &&
    is.na(s$universe_n) && is.na(s$market_n) &&
    identical(s$snapshot_ready, FALSE)
})
check("ynq_pool_counts counts unique tickers under industry keys", {
  cat <- data.frame(
    ticker = c("AAA", "AAA", "BBB"),
    industry_key = c("k1", "k1", "k2"),
    stringsAsFactors = FALSE
  )
  s <- ynq_pool_counts(cat, "k1")
  is.list(s) && identical(s$universe_n, 2L) && identical(s$market_n, 1L)
})
check("ynq_coerce_stats turns atomic NA into an empty list", {
  s <- ynq_coerce_stats(NA_real_)
  is.list(s) && length(s) == 0L && is.null(s$universe_n)
})
check("server Filter results uses ynq_pool_counts (no return inside stats)", {
  block <- regmatches(srv, regexpr(
    "stats = reactive\\(\\{[\\s\\S]*?refresh_token",
    srv,
    perl = TRUE
  ))
  length(block) == 1L &&
    grepl("ynq_pool_counts", block, fixed = TRUE) &&
    !grepl("return(NA_real_)", block, fixed = TRUE) &&
    !grepl("return(length", block, fixed = TRUE)
})
if (requireNamespace("shiny", quietly = TRUE)) {
  err_out <- tryCatch({
    shiny::testServer(function(input, output, session) {
      bad <- shiny::reactive({
        # Old bug: return() inside tryCatch exits the reactive with an atomic NA.
        list(universe_n = tryCatch({
          return(NA_real_)
          1
        }, error = function(e) 1))
      })
      output$counts <- shiny::renderUI({
        s <- ynq_coerce_stats(ynq_or(bad(), list()))
        shiny::tags$span(id = "n", "ok")
      })
      output$note <- shiny::renderText({
        s <- ynq_coerce_stats(ynq_or(bad(), list()))
        if (!isTRUE(s$snapshot_ready)) "pending" else "ready"
      })
    }, {
      out_ui <- output$counts
      out_txt <- output$note
      list(ui = out_ui, txt = out_txt)
    })
  }, error = function(e) e)
  check("Filter results outputs survive an atomic stats() value", {
    !inherits(err_out, "error")
  })
} else {
  cat("INFO shiny not installed; skipped Filter results testServer\n")
}

if (fail > 0L) {
  cat("FAILED ", fail, " check(s)\n", sep = "")
  quit(status = 1L)
}
cat("PASS test_query_conditions\n")
