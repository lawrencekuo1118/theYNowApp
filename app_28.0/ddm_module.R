# ==========================================
# ddm_module.R - 股利折現模型 (DDM) 後端模組
# ==========================================

ddm_module_server <- function(id, auto_calc_pulse = reactive(0L),
                              ddm_g = reactive(NULL), ddm_ke = reactive(NULL),
                              scraped_d0 = reactive(NULL),
                              summary_df = reactive(NULL), 
                              d_cash_flow = reactive(NULL), 
                              d_balance_sheet = reactive(NULL),
                              d_income_statement = reactive(NULL),
                              current_ticker = reactive(""),
                              quote_currency = reactive(NA),
                              financial_currency = reactive(NA),
                              capm_rf = reactive(NA),
                              capm_beta = reactive(NA),
                              capm_rm = reactive(NA),
                              use_estimated_re = reactive(FALSE),
                              ui_locale = reactive("zh-TW"), integrity_ready = reactive(TRUE)) {
  
  moduleServer(id, function(input, output, session) {
    .echo_guard <- ynow_input_echo_guard(input, session, current_ticker, function() if (identical(input$ddm_mode, "spm")) c("d0", "est_eps") else "d0")
    updateNumericInput <- .echo_guard$update


    .ddm_loc <- function() {
      tryCatch(normalize_ui_locale(ui_locale()), error = function(e) "zh-TW")
    }
    .ddm_str <- function(key) ui_str(key, .ddm_loc())
    
    .ddm_quote_shares <- function() {
      q_ccy <- tryCatch(quote_currency(), error = function(e) NULL)
      f_ccy <- tryCatch(financial_currency(), error = function(e) NULL)
      sh <- tryCatch(
        resolve_valuation_shares(
          d_balance_sheet(),
          summary_df(),
          ticker = tryCatch(current_ticker(), error = function(e) ""),
          quote_currency = q_ccy,
          financial_currency = f_ccy,
          locale = .ddm_loc()
        ),
        error = function(e) NULL
      )
      if (!is.null(sh) && is.finite(sh$shares) && sh$shares > 0) {
        # ADR／雙重股權：用約當報價股；報價幣≠財報幣且未約當 → 拒絕普通股 fallback
        if (shares_auto_adjust_method(sh$method)) return(sh$shares)
        f_eff <- infer_statement_currency(f_ccy, q_ccy, sh$method)
        if (isTRUE(adr_conversion_required(f_eff, q_ccy, sh$method)) ||
            isTRUE(fx_conversion_required(f_eff, q_ccy))) {
          return(NA_real_)
        }
        return(sh$shares)
      }
      f_eff0 <- infer_statement_currency(f_ccy, q_ccy, NULL)
      if (isTRUE(adr_conversion_required(f_eff0, q_ccy, NULL)) ||
          isTRUE(fx_conversion_required(f_eff0, q_ccy))) {
        return(NA_real_)
      }
      select_current_metric_any(d_balance_sheet(), SHARE_PATTERNS, "stock")
    }

    #' CF→D0 only when money units match session／quote (ADR FX already applied or same ccy).
    .ddm_cf_money_ok_for_d0 <- function(cf) {
      if (is.null(cf) || !is.data.frame(cf)) return(FALSE)
      q_ccy <- tryCatch(normalize_ccy(quote_currency()), error = function(e) NA_character_)
      f_ccy <- tryCatch(normalize_ccy(financial_currency()), error = function(e) NA_character_)
      mc <- tryCatch(normalize_ccy(attr(cf, "money_ccy")), error = function(e) NA_character_)
      if (is.na(mc)) mc <- f_ccy
      # Same statement／quote → OK; scaled CF tagged in quote／session USD／TWD → OK
      if (!statement_quote_units_differ(f_ccy, q_ccy)) return(TRUE)
      if (isTRUE(attr(cf, "money_scaled")) && !is.na(mc) && !is.na(q_ccy) &&
          (identical(mc, q_ccy) || identical(mc, "USD") || identical(mc, "TWD"))) {
        return(TRUE)
      }
      FALSE
    }

    # ==========================================
    # D0 uses explicit trailing annual DPS; missing values remain unavailable.
    # ==========================================
    .resolve_auto_d0 <- function() {
      d0 <- tryCatch(scraped_d0(), error = function(e) NA_real_)
      if (!is.numeric(d0) || length(d0) != 1L || !is.finite(d0) || d0 < 0) {
        d0 <- valuation_trailing_dps(summary_df())
      }
      if (is.finite(d0)) round(d0, 2) else NA_real_
    }

    .apply_auto_d0 <- function() {
      updateNumericInput(session, "d0", value = .resolve_auto_d0())
    }

    # 僅在「與中央 SGR 同步」時覆寫股利成長率 g
    observeEvent(list(ddm_g(), input$sync_g), {
      if (!isTRUE(input$sync_g)) return()
      req(ddm_g())
      if (is.null(input$g) || abs(ddm_g() - input$g) > 1e-4) {
        updateNumericInput(session, "g", value = ddm_g())
      }
    })
    
    observeEvent(ddm_ke(), {
      req(ddm_ke())
      if (is.null(input$ke) || abs(ddm_ke() - input$ke) > 1e-4) {
        updateNumericInput(session, "ke", value = ddm_ke())
      }
    })
    
    # ==========================================
    # 從當前財報動態計算 D0；g／Ke 依中央設定
    # ==========================================
    sync_ddm_to_financials <- function() {
      .apply_auto_d0()
      
      # --- 2. 股利 g：僅同步模式才套用中央值 ---
      if (isTRUE(input$sync_g) &&
          !is.null(ddm_g()) && is.numeric(ddm_g()) && length(ddm_g()) == 1 && !is.na(ddm_g())) {
        updateNumericInput(session, "g", value = round(as.numeric(ddm_g()), 2))
      }
      
      # --- 3. 同步折現率 (ke) ---
      if (!is.null(ddm_ke())) updateNumericInput(session, "ke", value = ddm_ke())
    }

    # 新搜尋先清成 0，避免留下上一檔的 D0；財報載入後再覆寫
    observeEvent(current_ticker(), {
      updateNumericInput(session, "d0", value = NA_real_)
    }, ignoreNULL = TRUE)

    observeEvent(d_cash_flow(), {
      sync_ddm_to_financials()
    }, ignoreNULL = TRUE)
    
    observeEvent(input$reset_ddm, {
      updateCheckboxInput(session, "sync_g", value = TRUE)
      updateRadioButtons(session, "ddm_mode", selected = APP_DEFAULTS$ddm_mode)
      updateNumericInput(session, "g_stage1", value = APP_DEFAULTS$ddm_g_stage1)
      updateNumericInput(session, "yr_stage1", value = APP_DEFAULTS$ddm_yr_stage1)
      sync_ddm_to_financials()
      showNotification(.ddm_str("ddm_reset_msg"), type = "message")
    })
    
    .ddm_calc_requested <- function() {
      btn <- suppressWarnings(as.integer(input$btn_calc_ddm)[1])
      pulse <- suppressWarnings(as.integer(auto_calc_pulse())[1])
      (is.finite(btn) && btn >= 1L) || (is.finite(pulse) && pulse >= 1L)
    }

    # DDM 核心：Gordon／SPM／二階段
    ddm_calc <- eventReactive(list(input$btn_calc_ddm, auto_calc_pulse()), {
      if (!isTRUE(integrity_ready())) return(list(status = "idle"))
      if (!isTRUE(.ddm_calc_requested())) {
        return(list(status = "idle"))
      }
      d0 <- suppressWarnings(as.numeric(input$d0)[1])
      g_in <- suppressWarnings(as.numeric(input$g)[1])
      ke_in <- suppressWarnings(as.numeric(input$ke)[1])
      if (!is.finite(d0) || d0 < 0) d0 <- 0
      if (!is.finite(g_in) || !is.finite(ke_in)) {
        return(list(status = "error", message = .ddm_str("ddm_err_inputs")))
      }
      g_dec <- g_in / 100
      ke_dec <- ke_in / 100
      mode <- as.character(input$ddm_mode %||% "gordon")[1]

      if (identical(mode, "two_stage")) {
        if (!(is.finite(d0) && d0 > 0)) {
          return(list(status = "error", message = .ddm_str("ddm_err_d0")))
        }
        g1 <- suppressWarnings(as.numeric(input$g_stage1)[1]) / 100
        n1 <- suppressWarnings(as.integer(input$yr_stage1)[1])
        if (!is.finite(g1)) g1 <- g_dec
        if (!is.finite(n1) || n1 < 1L) n1 <- 5L
        if (ke_dec <= g_dec) {
          return(list(status = "error", message = .ddm_str("ddm_err_r_le_g2")))
        }
        p0 <- .ddm_formula_two_stage(d0 = d0, g1 = g1, n = n1, g2 = g_dec, r = ke_dec)
        d1 <- d0 * (1 + g1)
        if (!is.finite(p0)) {
          return(list(status = "error", message = .ddm_str("ddm_err_two_stage")))
        }
        return(list(status = "success", value = round(p0, 2), d1 = round(d1, 2), mode = "two_stage"))
      }

      if (identical(mode, "spm")) {
        eps <- suppressWarnings(as.numeric(input$est_eps)[1])
        if (!is.finite(eps)) {
          return(list(status = "error", message = .ddm_str("ddm_err_spm_eps")))
        }
        if (ke_dec <= 0) {
          return(list(status = "error", message = .ddm_str("ddm_err_r_le_0")))
        }
        p0 <- .ddm_formula_spm(eps = eps, d = d0, g = g_dec, r = ke_dec)
        if (!is.finite(p0)) {
          return(list(status = "error", message = .ddm_str("ddm_err_spm")))
        }
        return(list(
          status = "success", value = round(p0, 2), d1 = round(d0, 2),
          eps = round(eps, 2), mode = "spm"
        ))
      }

      # Gordon: D0≤0 is not a usable fair value (would silently yield 0)
      if (!(is.finite(d0) && d0 > 0)) {
        return(list(status = "error", message = .ddm_str("ddm_err_d0")))
      }
      if (ke_dec <= g_dec) {
        return(list(status = "error", message = .ddm_str("ddm_err_r_le_g")))
      }
      d1 <- d0 * (1 + g_dec)
      p0 <- d1 / (ke_dec - g_dec)
      return(list(status = "success", value = round(p0, 2), d1 = round(d1, 2), mode = "gordon"))
    }, ignoreNULL = FALSE)

    # Toast on DDM failure (mobile Lite never opens the DDM tab banner)
    .ddm_fail_sig <- reactiveVal("")
    observeEvent(list(input$btn_calc_ddm, auto_calc_pulse()), {
      if (!isTRUE(.ddm_calc_requested())) return()
      res <- tryCatch(ddm_calc(), error = function(e) NULL)
      if (is.null(res) || !identical(res$status, "error")) return()
      msg <- as.character(res$message %||% "")[1]
      if (!nzchar(msg)) return()
      sig <- paste(current_ticker() %||% "", msg, sep = "|")
      if (identical(.ddm_fail_sig(), sig)) return()
      .ddm_fail_sig(sig)
      showNotification(
        msg,
        type = "error",
        duration = 10,
        id = "ynow_ddm_calc_fail"
      )
    }, ignoreInit = TRUE)

    .ddm_calc_snapshot <- function() {
      if (!isTRUE(.ddm_calc_requested())) return(NULL)
      res <- tryCatch(ddm_calc(), error = function(e) NULL)
      if (is.null(res) || identical(res$status, "idle")) return(NULL)
      res
    }

    output$ui_ddm_result <- renderUI({
      res <- .ddm_calc_snapshot()
      if (is.null(res) || !identical(res$status, "error")) return(NULL)
      div(style = "color: #d9534f; font-weight: bold; padding: 10px; background-color: #fdf2f2; border-left: 4px solid #d9534f; margin-bottom: 10px;", res$message)
    })

    output$ibx_ddm_price <- renderInfoBox({
      res <- .ddm_calc_snapshot()
      val <- if (is.null(res) || !identical(res$status, "success")) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), res$value)
      }
      infoBox(
        .ddm_str("ddm_ibx_ps"),
        ynow_model_result_num(val),
        icon = icon("hand-holding-usd"), color = "yellow", fill = TRUE
      )
    })

    output$ibx_ddm_d1 <- renderInfoBox({
      res <- .ddm_calc_snapshot()
      title <- if (!is.null(res) && identical(res$mode, "two_stage")) {
        .ddm_str("ddm_ibx_d1_two")
      } else if (!is.null(res) && identical(res$mode, "spm")) {
        .ddm_str("ddm_ibx_d_spm")
      } else {
        .ddm_str("ddm_ibx_d1")
      }
      val <- if (is.null(res) || !identical(res$status, "success")) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), res$d1)
      }
      infoBox(title, val, icon = icon("money-bill-wave"), color = "aqua", fill = TRUE)
    })

    output$vtxt_ddm_setting_details <- renderUI({
      mode <- as.character(input$ddm_mode %||% "gordon")[1]
      d0 <- suppressWarnings(as.numeric(input$d0)[1])
      g <- suppressWarnings(as.numeric(input$g)[1])
      ke <- suppressWarnings(as.numeric(input$ke)[1])
      mode_lab <- if (identical(mode, "two_stage")) {
        "two_stage"
      } else if (identical(mode, "spm")) {
        "spm"
      } else {
        "gordon"
      }
      extra <- ""
      if (identical(mode, "two_stage")) {
        g1 <- suppressWarnings(as.numeric(input$g_stage1)[1])
        n1 <- suppressWarnings(as.integer(input$yr_stage1)[1])
        extra <- glue::glue("<b>{.ddm_str('ddm_detail_high')}</b> {sprintf(.ddm_str('ddm_detail_years_g1'), if (is.finite(n1)) n1 else '—', if (is.finite(g1)) paste0(g1, '%') else '—')} <br/>")
      }
      if (identical(mode, "spm")) {
        eps <- suppressWarnings(as.numeric(input$est_eps)[1])
        eps_txt <- if (is.finite(eps)) paste0(money_prefix(quote_currency()), round(eps, 2)) else "—"
        extra <- glue::glue("<b>EPS (E)：</b> {eps_txt} <br/>")
      }
      d0_txt <- if (is.finite(d0)) paste0(money_prefix(quote_currency()), round(d0, 2)) else "—"
      g_txt <- if (is.finite(g)) paste0(g, "%") else "—"
      ke_txt <- if (is.finite(ke)) paste0(ke, "%") else "—"
      d_label <- if (identical(mode, "spm")) .ddm_str("ddm_d_spm_label") else .ddm_str("ddm_d0_label")
      g_label <- if (identical(mode, "spm")) .ddm_str("ddm_g_spm_label") else .ddm_str("ddm_g_gordon_label")
      HTML(glue::glue("<div style='padding: 15px; background: #fcfcfc; border: 1px solid #eee; font-size: 14px;'>
                  <b>{.ddm_str('ddm_detail_mode')}</b> {mode_lab} <br/>
                  {extra}<b>{d_label}:</b> {d0_txt} <br/>
                  <b>{g_label}:</b> {g_txt} <br/>
                  <b>{.ddm_str('ddm_detail_ke')}</b> {ke_txt}</div>"))
    })

    # DDM：Gordon／SPM／二階段；單位 D0（SPM 另含 EPS）
    output$param_sensitivity_table <- renderTable({
      shock_pct <- if (exists("PARAM_SENSITIVITY_SHOCK", inherits = TRUE)) PARAM_SENSITIVITY_SHOCK else 0.01
      d0 <- suppressWarnings(as.numeric(input$d0)[1])
      g0 <- suppressWarnings(as.numeric(input$g)[1])
      ke0 <- suppressWarnings(as.numeric(input$ke)[1])
      mode <- as.character(input$ddm_mode %||% "gordon")[1]
      g1_0 <- suppressWarnings(as.numeric(input$g_stage1)[1])
      n1_0 <- suppressWarnings(as.numeric(input$yr_stage1)[1])
      eps0 <- suppressWarnings(as.numeric(input$est_eps)[1])
      if (!is.finite(g1_0)) g1_0 <- g0
      if (!is.finite(n1_0) || n1_0 < 1) n1_0 <- 5
      .p <- function(d0u = 1, g_pct = g0, ke_pct = ke0, g1_pct = g1_0, n1 = n1_0, eps_u = eps0) {
        if (identical(mode, "two_stage")) {
          .ddm_formula_two_stage(
            d0 = d0u, g1 = g1_pct / 100, n = n1, g2 = g_pct / 100, r = ke_pct / 100
          )
        } else if (identical(mode, "spm")) {
          .ddm_formula_spm(
            eps = eps_u, d = d0u, g = g_pct / 100, r = ke_pct / 100
          )
        } else {
          .ddm_formula_p0(d0 = d0u, g = g_pct / 100, r = ke_pct / 100)
        }
      }
      v0 <- if (identical(mode, "spm")) .p(d0u = if (is.finite(d0)) d0 else 0) else .p()
      loc <- .ddm_loc()
      validate(need(
        is.finite(v0),
        if (identical(mode, "spm")) {
          .ddm_str("ddm_sens_need_spm")
        } else {
          .ddm_str("ddm_sens_need_gordon")
        }
      ))
      .rel <- function(x, sign = -1) .param_rel_shock(x, sign = sign, shock = shock_pct)
      d0_show <- if (is.finite(d0)) d0 else 1
      d0_unit <- if (is.finite(d0)) money_prefix(quote_currency()) else "x"
      d0_label <- if (identical(mode, "spm")) .ddm_str("ddm_sens_d_spm") else .ddm_str("ddm_d0_label")
      rows <- list(
        .param_sensitivity_infl_row(
          d0_label, d0_show, d0_unit, v0,
          if (identical(mode, "spm")) .p(d0u = d0_show * (1 - shock_pct)) else .p(d0u = 1 - shock_pct),
          if (identical(mode, "spm")) .p(d0u = d0_show * (1 + shock_pct)) else .p(d0u = 1 + shock_pct),
          if (identical(mode, "spm")) .ddm_str("ddm_sens_note_spm_d") else .ddm_str("ddm_sens_note_d0"),
          locale = loc
        )
      )
      if (identical(mode, "spm") && .param_sensitivity_rel_ok(eps0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          "EPS (E)", eps0, money_prefix(quote_currency()), v0,
          .p(eps_u = .rel(eps0, -1)),
          .p(eps_u = .rel(eps0, +1)),
          .ddm_str("ddm_sens_note_spm_eps"),
          locale = loc
        )
      }
      if (identical(mode, "two_stage") && .param_sensitivity_rel_ok(g1_0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          .ddm_str("ddm_sens_g1"), g1_0, "%", v0,
          .p(g1_pct = .rel(g1_0, -1)),
          .p(g1_pct = .rel(g1_0, +1)),
          .ddm_str("ddm_sens_note_g1"),
          locale = loc
        )
      }
      g_label <- if (identical(mode, "two_stage")) {
        .ddm_str("ddm_sens_g2")
      } else if (identical(mode, "spm")) {
        .ddm_str("ddm_sens_g_spm")
      } else {
        .ddm_str("ddm_sens_g_gordon")
      }
      if (.param_sensitivity_rel_ok(g0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          g_label, g0, "%", v0,
          .p(g_pct = .rel(g0, -1)),
          .p(g_pct = .rel(g0, +1)),
          if (identical(mode, "two_stage")) {
            .ddm_str("ddm_sens_note_g2")
          } else if (identical(mode, "spm")) {
            .ddm_str("ddm_sens_note_spm_g")
          } else {
            .ddm_str("ddm_sens_note_gordon_g")
          },
          locale = loc
        )
      }
      if (.param_sensitivity_rel_ok(ke0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          .ddm_str("ddm_sens_ke"), ke0, "%", v0,
          .p(ke_pct = .rel(ke0, -1)),
          .p(ke_pct = .rel(ke0, +1)),
          if (identical(mode, "spm")) {
            .ddm_str("ddm_sens_note_spm_ke")
          } else {
            .ddm_str("ddm_sens_note_gordon_ke")
          },
          locale = loc
        )
      }
      if (isTRUE(use_estimated_re())) {
        rf0 <- suppressWarnings(as.numeric(capm_rf())[1])
        beta0 <- suppressWarnings(as.numeric(capm_beta())[1])
        rm0 <- suppressWarnings(as.numeric(capm_rm())[1])
        capm_rows <- .param_sensitivity_capm_ke_rows(
          v0, function(ke_pct) .p(ke_pct = ke_pct),
          rf0, beta0, rm0, shock = shock_pct, locale = loc
        )
        if (length(capm_rows)) rows <- c(rows, capm_rows)
      }
      .param_sensitivity_sort_by_abs_eps(do.call(rbind, rows))
    }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")
    
    # ==========================================
    # D0
    # ==========================================
    output$ibx_d0_scraped <- renderInfoBox({
      d0_sc <- tryCatch(scraped_d0(), error = function(e) 0)
      d0_sc <- suppressWarnings(as.numeric(d0_sc)[1])
      if (!is.finite(d0_sc) || d0_sc < 0) d0_sc <- 0
      val <- paste0(money_prefix(quote_currency()), round(d0_sc, 2))
      infoBox(.ddm_str("ddm_ibx_d0_scraped"), val, icon = icon("money-bill-wave"), color = "aqua", fill = TRUE)
    })
    
    output$ibx_d0_eps <- renderInfoBox({
      df <- summary_df()
      val <- if(!is.null(df) && "EPS (TTM)" %in% df$Item) df$Value[df$Item == "EPS (TTM)"] else "N/A"
      infoBox(.ddm_str("ddm_ibx_eps_ttm"), val, icon = icon("chart-bar"), color = "green", fill = TRUE)
    })
    
    output$ibx_d0_payout <- renderInfoBox({
      d0 <- scraped_d0()
      df <- summary_df()
      eps_str <- if(!is.null(df) && "EPS (TTM)" %in% df$Item) df$Value[df$Item == "EPS (TTM)"] else NA
      eps_val <- suppressWarnings(as.numeric(eps_str))
      
      payout <- if(!is.na(d0) && !is.na(eps_val) && eps_val > 0) round((d0 / eps_val) * 100, 2) else NA
      val <- if(is.na(payout)) "N/A" else paste0(payout, "%")
      infoBox(.ddm_str("ddm_ibx_payout"), val, icon = icon("percent"), color = "purple", fill = TRUE)
    })
    
    observeEvent(summary_df(), {
      eps <- valuation_trailing_eps(summary_df(), d_income_statement())
      updateNumericInput(session, "est_eps", value = eps)
    })

    observeEvent(input$calc_d0_payout, {
      req(input$est_eps, input$est_payout)
      new_d0 <- input$est_eps * (input$est_payout / 100)
      
      updateNumericInput(session, "d0", value = round(new_d0, 2))
      output$txt_d0_payout_res <- renderUI({
        val <- paste0(money_prefix(quote_currency()), round(new_d0, 2))
        HTML(paste0(
          "<div style='color: #00a65a; font-weight: bold;'>",
          htmltools::htmlEscape(gsub("{val}", val, .ddm_str("ddm_d0_updated"), fixed = TRUE)),
          "</div>"
        ))
      })
      showNotification(.ddm_str("ddm_d0_payout_ok"), type = "message")
    })
    
    observeEvent(input$calc_d0_average, {
      req(d_cash_flow(), d_balance_sheet(), input$cycle_years)
      cf <- d_cash_flow()
      if (!isTRUE(.ddm_cf_money_ok_for_d0(cf))) {
        showNotification(
          .ddm_str("ddm_d0_avg_fx"),
          type = "error"
        )
        return()
      }

      div_paid_seq <- select_clean_metric_row_any(cf,
        c("^Common Stock Dividend Paid$", "^Common Stock Dividends Paid$"), include_ttm = FALSE)
      if (all(!is.finite(div_paid_seq))) {
        total <- select_clean_metric_row(cf, "^Cash Dividends Paid$", include_ttm = FALSE)
        preferred <- select_clean_metric_row_any(cf,
          c("^Preferred Stock Dividend Paid$", "^Preferred Dividends Paid$"), include_ttm = FALSE)
        div_paid_seq <- if (length(total) == length(preferred)) abs(total) - abs(preferred) else NA_real_
      }
      ctx <- .ynow_currency_context()
      from_ccy <- attr(cf, "money_ccy") %||% financial_currency()
      div_paid_seq <- money_to_session(div_paid_seq, from_ccy, quote_currency(), ctx$fx_usd_twd)
      shares <- .ddm_quote_shares()
      
      n_years <- min(input$cycle_years, length(div_paid_seq))
      valid_divs <- abs(na.omit(div_paid_seq[1:n_years]))
      
      avg_div <- mean(valid_divs)
      new_d0 <- if (!is.na(shares) && shares > 0) avg_div / shares else NA_real_
      if (is.na(new_d0)) {
        showNotification(.ddm_str("ddm_d0_avg_shares"), type = "error")
        return()
      }
      ui_text <- paste0(money_prefix(quote_currency()), round(new_d0, 2))
      
      updateNumericInput(session, "d0", value = round(new_d0, 2))
      output$txt_d0_avg_res <- renderUI({
        HTML(paste0(
          "<div style='color: #00a65a; font-weight: bold;'>",
          htmltools::htmlEscape(gsub("{val}", ui_text, .ddm_str("ddm_d0_updated"), fixed = TRUE)),
          "</div>"
        ))
      })
      showNotification(.ddm_str("ddm_d0_avg_ok"), type = "message")
    })
    
    return(list(
      source_ready = .echo_guard$ready,
      ddm_price = reactive({
        res <- tryCatch(ddm_calc(), error = function(e) NULL)
        if (!is.null(res) && identical(res$status, "success")) res$value else NA
      })
    ))
  })
}
