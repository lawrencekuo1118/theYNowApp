# ==========================================
# fcf_projection_module.R - 自由現金流 (FCF) 預測模組
# ==========================================

# ==========================================
# 🖥️ 前端 UI 介面
# ==========================================
fcf_projection_module_ui <- function(id) {
  # 建立 Namespace 函數
  ns <- NS(id) 
  
  tabPanel(
    title = span(textOutput(ns("fcf_tab_title"), inline = TRUE)),
    value = "fcf_projection",
    icon = icon("seedling"),
    tags$div(
      `data-ynow-lock` = "section:fcf_projection",
           # Near-term g + terminal SGR KPIs live on this growth tab (not DCF Overview / body).
           # Tone classes match NAV/RI graduated model-accent scale (not neon AdminLTE lime).
           fluidRow(
             class = "ynow-model-kpi-row",
             column(
               6, class = "ynow-model-kpi-tone-2",
               infoBoxOutput("ibx_estimated_g", width = NULL)
             ),
             column(
               6, class = "ynow-model-kpi-tone-3",
               infoBoxOutput("ibx_sgr", width = NULL)
             )
           ),
           fluidRow(
             class = "ynow-model-kpi-row",
             column(4, class = "ynow-model-kpi-tone-2", valueBoxOutput(ns("vbx_est_ocf"), width = 12)),
             column(
               4, class = "ynow-model-kpi-result ynow-model-kpi-outline",
               `data-ynow-lock` = "output:fcf_est",
               valueBoxOutput(ns("vbx_est_fcf"), width = 12)
             ),
             column(4, class = "ynow-model-kpi-tone-3", valueBoxOutput(ns("vbx_est_g_fund"), width = 12))
           ),
           
           fluidRow(
             uiOutput(ns("fcf_formula_banner"))
           ),

           # 公式橫幅正下方：預估營收成長率；同列右側為 25% 防呆（僅 raw g > 25% 時顯示）
           fluidRow(
             column(
               width = 7,
               selectInput(
                 "g_growth_method", ui_i18n("fcf_g_method_label"),
                 choices = c(
                   "Fundamental RR×ROIC" = "fundamental",
                   "Revenue CAGR" = "cagr",
                   "Revenue YoY average" = "mean",
                   "Revenue YoY median" = "median",
                   "Revenue last year" = "last_year",
                   "Custom revenue growth" = "custom"
                 ),
                 selected = APP_DEFAULTS$g_growth_method
               ),
               conditionalPanel(
                 condition = "input.g_growth_method == 'custom'",
                 numericInput("custom_g", ui_i18n("fcf_custom_g_label"), value = APP_DEFAULTS$custom_g)
               ),
               conditionalPanel(
                 condition = "input.g_growth_method != 'custom'",
                 tags$div(
                   style = "margin-top: 4px; padding-left: 2px;",
                   uiOutput(ns("g_result_display"))
                 )
               )
             ),
             column(
               width = 5,
               tags$div(
                 style = "margin-top: 25px;",
                 conditionalPanel(
                   condition = "output.show_g_ceiling == true",
                   ns = ns,
                   checkboxInput(
                     ns("apply_g_ceiling"),
                     tags$span(
                       style = "color: #d35400; font-weight: bold;",
                       ui_i18n("fcf_g_ceiling_label")
                     ),
                     value = isTRUE(APP_DEFAULTS$apply_g_ceiling)
                   )
                 )
               )
             )
           ),
           uiOutput(ns("fcf_help_growth")),

           # 成長率選單正下方、六個輸入格正上方：參數拆解說明
           div(
             style = "background-color: #f9f9f9; padding: 15px; border-left: 4px solid #00a65a; margin: 12px 0 16px 0;",
             h4(tags$b(ui_i18n("fcf_decomp_title"))),
             p(ui_i18n("fcf_decomp_body")),
             p(
               class = "ynow-fcf-param-symbols help-block",
               style = "font-size: 13px; color: #7f8c8d; margin-top: 5px; margin-bottom: 0px;",
               ui_i18n("fcf_param_symbols")
             )
           ),
           
           fluidRow(
             column(
               12,
               actionButton(
                 ns("btn_sync_fcf_params"),
                 tagList(icon("sync"), tags$span(ui_i18n("fcf_sync_from_statements"))),
                 class = "btn-sm",
                 style = "background-color: #222222; color: #ffffff; border: 1px solid #555555; font-size: 12px; padding: 4px 12px; border-radius: 4px;"
               )
             )
           ),
           br(),
           
           tags$p(
             id = "ynow_fcf_revenue_shared_help",
             class = "help-block",
             ui_i18n("fcf_revenue_shared_help")
           ),
           # Six FCF inputs in IS → reinvestment → BS (IC) order, stacked like the
           # FCFF identity. Input IDs and valuation math are unchanged.
           tags$div(
             class = "ynow-fcf-param-stack",
             `data-ynow-fcf-param-order` = "revenue,nopat,da,capex,delta_nwc,ic",
             tags$div(
               class = "ynow-fcf-param-step",
               tags$div(
                 class = "ynow-fcf-param-step-label",
                 ui_i18n("fcf_param_step_is")
               ),
               tags$div(
                 class = "ynow-fcf-param-row ynow-fcf-param-row--anchor",
                 tags$span(class = "ynow-fcf-param-op", " "),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   lock_numeric_input(
                     numericInput(ns("fcf_revenue"), ui_i18n("fcf_param_revenue"), value = 100)
                   )
                 )
               ),
               tags$div(
                 class = "ynow-fcf-param-row",
                 tags$span(class = "ynow-fcf-param-op", " "),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   numericInput(ns("fcf_nopat"), ui_i18n("fcf_param_nopat"), value = 0)
                 )
               ),
               tags$div(
                 class = "ynow-fcf-param-row",
                 tags$span(class = "ynow-fcf-param-op ynow-fcf-param-op--plus", "+"),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   numericInput(ns("fcf_depreciation"), ui_i18n("fcf_param_da"), value = 0)
                 )
               )
             ),
             tags$div(
               class = "ynow-fcf-param-step",
               tags$div(
                 class = "ynow-fcf-param-step-label",
                 ui_i18n("fcf_param_step_reinvest")
               ),
               tags$div(
                 class = "ynow-fcf-param-row",
                 tags$span(class = "ynow-fcf-param-op ynow-fcf-param-op--minus", "−"),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   numericInput(ns("fcf_capex"), ui_i18n("fcf_param_capex"), value = 0)
                 )
               ),
               tags$div(
                 class = "ynow-fcf-param-row",
                 tags$span(class = "ynow-fcf-param-op ynow-fcf-param-op--minus", "−"),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   numericInput(ns("fcf_delta_nwc"), ui_i18n("fcf_param_delta_nwc"), value = 0)
                 )
               )
             ),
             tags$p(
               class = "ynow-fcf-param-identity",
               ui_i18n("fcf_param_identity")
             ),
             tags$div(
               class = "ynow-fcf-param-step ynow-fcf-param-step--ic",
               tags$div(
                 class = "ynow-fcf-param-step-label",
                 ui_i18n("fcf_param_step_ic")
               ),
               tags$div(
                 class = "ynow-fcf-param-row",
                 tags$span(class = "ynow-fcf-param-op", " "),
                 tags$div(
                   class = "ynow-fcf-param-field",
                   numericInput(
                     ns("fcf_invested_capital"),
                     ui_i18n("fcf_param_ic"),
                     value = NA_real_
                   )
                 )
               ),
               uiOutput(ns("fcf_ic_proxy_help")),
               tags$p(
                 class = "ynow-fcf-param-ic-note help-block",
                 ui_i18n("fcf_param_ic_note")
               )
             )
           ),

           # 前瞻比率屬 FCFF 預測假設（非 Sensitivity）：空白則用當期絕對金額推算佔比
           fluidRow(
             box(
               title = tagList(icon("percent"), ui_i18n("fcf_proj_box_title")),
               width = 12, status = "danger", solidHeader = TRUE,
               uiOutput(ns("fcf_help_proj_rates")),
               fluidRow(
                 column(
                   width = 6,
                   h4(tags$b(ui_i18n("fcf_capex_rate_title"))),
                   numericInput(ns("proj_capex_rate"), "CapEx / Revenue (%):", value = NA, step = 0.01),
                   uiOutput(ns("txt_hist_capex")),
                   checkboxInput(
                     ns("apply_capex_spike_smooth"),
                     ui_i18n("fcf_capex_spike_enable"),
                     value = isTRUE(APP_DEFAULTS$apply_capex_spike_smooth)
                   ),
                   fluidRow(
                     column(
                       6,
                       numericInput(
                         ns("capex_spike_mult"),
                         ui_i18n("fcf_capex_spike_mult"),
                         value = APP_DEFAULTS$capex_spike_mult,
                         min = 1.05, max = 3, step = 0.05
                       )
                     ),
                     column(
                       6,
                       numericInput(
                         ns("capex_spike_avg_years"),
                         ui_i18n("fcf_capex_spike_years"),
                         value = APP_DEFAULTS$capex_spike_avg_years,
                         min = 2, max = 10, step = 1
                       )
                     )
                   ),
                   tags$p(
                     style = "font-size: 12px; color: #7f8c8d; margin-top: 0;",
                     ui_i18n("fcf_capex_spike_help")
                   ),
                   uiOutput(ns("txt_capex_spike_status")),
                   h6(helpText(ui_i18n("fcf_capex_blank_help")))
                 ),
                 column(
                   width = 6,
                   h4(tags$b(ui_i18n("fcf_nwc_rate_title"))),
                   numericInput(ns("proj_nwc_rate"), "ΔNWC / ΔRevenue (%)", value = NA, step = 0.01),
                   uiOutput(ns("txt_hist_nwc")),
                   h6(helpText(ui_i18n("fcf_nwc_blank_help"))),
                   tags$div(
                     style = "margin-top:10px;",
                     checkboxInput(
                       ns("nopat_fade_on"),
                       ui_i18n("fcf_fade_on"),
                       value = FALSE
                     ),
                     conditionalPanel(
                       condition = "input['mod_fcf-nopat_fade_on'] == true",
                       numericInput(
                         ns("nopat_fade_terminal"),
                         ui_i18n("fcf_fade_terminal"),
                         value = NA, step = 0.1
                       )
                     ),
                     tags$p(
                       style = "font-size:12px; color:#7f8c8d; margin-top:0;",
                       ui_i18n("fcf_fade_help")
                     )
                   )
                 )
               )
             )
           ),
           
           # 動態預測表與圖表展示區
           uiOutput(ns("title_dynamic_years")),
           
           # 即時缺值警告橫幅的顯示區塊
           uiOutput(ns("alert_missing_values")),
           
           fluidRow(
             column(
               12,
               div(
                 style = "overflow-x: auto; background-color: white; padding: 15px; border-radius: 5px; box-shadow: 0 1px 3px rgba(0,0,0,0.1);",
                 uiOutput(ns("fcf_table_slot"))
               )
             )
           )
    ) # data-ynow-lock section:fcf_projection
  )
}

# ==========================================
# ⚙️ 後端 Server 邏輯
# ==========================================
fcf_projection_module_server <- function(
    id,
    d_income_statement,
    d_balance_sheet,
    d_cash_flow,
    calc_trigger,
    input_mode       = reactive(NULL),
    input_years,
    sgr              = reactive(NULL),
    g_stage1         = reactive(NULL),
    g_stage2         = sgr,
    yr_stage1        = reactive(NULL),
    input_capex_rate = reactive(NA), 
    input_nwc_rate   = reactive(NA),
    input_manual_fcf = reactive(NULL),
    global_est_g     = reactive(NULL),
    global_g_method  = reactive(NULL),
    global_raw_g     = reactive(NULL),
    dcf_claim        = reactive("fcff"),
    fcfe_interest_after_tax = reactive(0),
    fcfe_debt0       = reactive(0),
    fcfe_g           = reactive(0),
    tax_ratio        = reactive(NULL),
    shared_bridge    = NULL,
    ui_locale = reactive("en"),
    pane_open = NULL
) {
  
  moduleServer(id, function(input, output, session) {
    .echo_guard <- ynow_input_echo_guard(
      input, session, shiny::reactive(list(d_income_statement(), d_cash_flow())),
      c("fcf_nopat", "fcf_depreciation", "fcf_capex", "fcf_delta_nwc", "fcf_invested_capital")
    )
    updateNumericInput <- .echo_guard$update
    ic_sync_meta <- shiny::reactiveVal(list(used_nonop_proxy = FALSE, ok = FALSE))

    ns <- session$ns

    output$fcf_table_slot <- renderUI({
      if (is.function(pane_open)) shiny::req(isTRUE(pane_open()))
      DT::dataTableOutput(ns("tbl_fcf_projection"))
    })

    claim_val <- reactive(as.character(dcf_claim() %||% "fcff")[1])
    claim_fcfe <- reactive(dcf_claim_is_fcfe(claim_val()))
    cf_tag <- reactive(dcf_cf_tag(claim_val()))
    .fcf_loc <- function() {
      tryCatch(normalize_ui_locale(ui_locale()), error = function(e) "en")
    }
    cf_full <- reactive(dcf_cf_full_label(claim_val(), .fcf_loc()))

    output$fcf_tab_title <- renderText({ cf_tag() })
    outputOptions(output, "fcf_tab_title", suspendWhenHidden = FALSE)

    output$fcf_formula_banner <- renderUI({
      div(
        dcf_formula_banner_txt(claim_val()),
        style = "font-size: 18px; font-weight: bold; color: #2C3E50; text-align: center; margin-bottom: 15px; padding: 10px; background-color: #F2F4F4; border-radius: 8px; white-space: pre-line;"
      )
    })

    output$fcf_help_growth <- renderUI({
      helpText(gsub("{tag}", cf_tag(), ui_str("fcf_help_growth", .fcf_loc()), fixed = TRUE))
    })

    output$fcf_help_proj_rates <- renderUI({
      tags$p(
        style = "font-size:13px; color:#555; margin-top:0;",
        gsub("{tag}", cf_tag(), ui_str("fcf_help_proj_rates", .fcf_loc()), fixed = TRUE)
      )
    })

    .capex_spike_settings <- reactive({
      enabled <- if (!is.null(input$apply_capex_spike_smooth)) {
        isTRUE(input$apply_capex_spike_smooth)
      } else {
        isTRUE(APP_DEFAULTS$apply_capex_spike_smooth)
      }
      mult <- suppressWarnings(as.numeric(input$capex_spike_mult)[1])
      if (!is.finite(mult) || mult <= 1) {
        mult <- as.numeric(APP_DEFAULTS$capex_spike_mult)
      }
      avg_n <- suppressWarnings(as.integer(input$capex_spike_avg_years)[1])
      if (!is.finite(avg_n) || avg_n < 2L) {
        avg_n <- as.integer(APP_DEFAULTS$capex_spike_avg_years)
      }
      prior_n <- suppressWarnings(as.integer(APP_DEFAULTS$capex_spike_prior_years)[1])
      if (!is.finite(prior_n) || prior_n < 1L) prior_n <- 2L
      prior_n <- min(prior_n, avg_n - 1L)
      list(enabled = enabled, mult = mult, avg_n = avg_n, prior_n = prior_n)
    })

    .capex_spike_diag <- function(cap_hist, rev_hist, settings) {
      cap_hist <- suppressWarnings(as.numeric(cap_hist))
      rev_hist <- suppressWarnings(as.numeric(rev_hist))
      if (length(cap_hist) < 1L || length(rev_hist) < 1L) {
        return(list(ok = FALSE))
      }
      latest_m <- abs(cap_hist[1]) / rev_hist[1]
      if (!is.finite(latest_m) || !is.finite(rev_hist[1]) || rev_hist[1] == 0) {
        return(list(ok = FALSE))
      }
      prior <- avg_ratio_newest(abs(cap_hist[-1]), rev_hist[-1], n = settings$prior_n)
      avg_m <- avg_ratio_newest(abs(cap_hist), rev_hist, n = settings$avg_n)
      spike <- isTRUE(settings$enabled) && ratio_spike_vs_prior(
        abs(cap_hist), rev_hist,
        prior_n = settings$prior_n,
        mult = settings$mult
      )
      list(
        ok = TRUE,
        latest_pct = latest_m * 100,
        prior_pct = if (is.finite(prior)) prior * 100 else NA_real_,
        avg_pct = if (is.finite(avg_m)) avg_m * 100 else NA_real_,
        spike = spike,
        use_avg = isTRUE(spike) && is.finite(avg_m),
        margin = if (isTRUE(spike) && is.finite(avg_m)) avg_m else latest_m
      )
    }

    # 僅當實際預估成長率（封頂前）> 25% 時顯示防呆勾選；剛出現時預設勾選
    g_ceiling_was_visible <- reactiveVal(FALSE)
    show_g_ceiling_flag <- reactive({
      raw <- suppressWarnings(as.numeric(global_raw_g())[1])
      is.finite(raw) && raw > 25
    })
    output$show_g_ceiling <- reactive({ show_g_ceiling_flag() })
    outputOptions(output, "show_g_ceiling", suspendWhenHidden = FALSE)
    observe({
      show <- isTRUE(show_g_ceiling_flag())
      was <- isolate(g_ceiling_was_visible())
      if (show && !isTRUE(was)) {
        updateCheckboxInput(session, "apply_g_ceiling", value = TRUE)
      }
      g_ceiling_was_visible(show)
    })
    
    # 🧮 輔助：歷史參數萃取
    extract_dcf_parameters <- function(df_is, df_cf, df_bs) {
      aligned <- align_financial_flows(df_is, df_cf, include_ttm = FALSE)
      df_is <- aligned$income
      df_cf <- aligned$cashflow
      periods <- intersect(names(df_is)[-1], names(df_bs)[-1])
      if (!length(periods)) return(list(tax_rate = NA_real_, tax_rate_source = "unavailable_period", net_capex_margin = NA_real_, nwc_margin = NA_real_))
      df_is <- df_is[, c(names(df_is)[1], periods), drop = FALSE]
      df_cf <- df_cf[, c(names(df_cf)[1], periods), drop = FALSE]
      df_bs <- df_bs[, c(names(df_bs)[1], periods), drop = FALSE]
      revenue    <- select_clean_metric_row(df_is, "Total Revenue", include_ttm = FALSE)
      op_income  <- select_clean_metric_row(df_is, "Operating Income", include_ttm = FALSE)
      income_tax <- select_clean_metric_row_any(df_is, c("^Income Tax Expense$", "^Tax Provision$"), include_ttm = FALSE)
      pre_tax    <- select_clean_metric_row(df_is, "Pretax Income", include_ttm = FALSE)
      capex <- select_clean_metric_row(df_cf, "Capital Expenditure", include_ttm = FALSE)
      if (all(is.na(capex))) capex <- select_clean_metric_row(df_cf, "Capital Expenditures", include_ttm = FALSE)
      
      depre <- statement_da_series(df_cf, df_is, include_ttm = FALSE)
      depre_val <- depre
      
      curr_assets <- select_clean_metric_row(df_bs, "Current Assets", include_ttm = FALSE)
      cash        <- select_clean_metric_row(df_bs, "Cash And Cash Equivalents", include_ttm = FALSE)
      curr_liab   <- select_clean_metric_row(df_bs, "Current Liabilities", include_ttm = FALSE)
      st_debt     <- select_clean_metric_row(df_bs, "Current Debt", include_ttm = FALSE)
      if (all(is.na(st_debt))) st_debt <- rep(0, length(curr_liab))
      
      non_cash_ca <- curr_assets - cash
      non_debt_cl <- curr_liab - st_debt
      nwc <- non_cash_ca - non_debt_cl
      
      tax_missing <- is.na(pre_tax) | pre_tax == 0 | is.na(income_tax)
      tax_rate <- ifelse(tax_missing, statutory_tax_ratio(), income_tax / pre_tax)
      tax_rate <- pmax(0, pmin(tax_rate, 0.5)) 
      
      net_capex <- abs(capex) - depre_val
      net_capex_margin <- net_capex / revenue
      
      # 當期 - 前期（向量已為 最新財年 → 最舊財年）
      delta_nwc <- c(nwc[-length(nwc)] - nwc[-1], NA)
      delta_rev <- c(revenue[-length(revenue)] - revenue[-1], NA)
      
      nwc_margin <- ifelse(is.na(delta_rev) | delta_rev == 0, NA_real_, delta_nwc / delta_rev)
      
      calc_tax <- mean(tax_rate, na.rm = TRUE)
      calc_net_capex <- mean(net_capex_margin[1:2], na.rm = TRUE) 
      calc_nwc <- mean(nwc_margin[1:2], na.rm = TRUE)
      tax_fallback <- is.nan(calc_tax) || isTRUE(any(tax_missing))
      
      return(list(
        tax_rate         = if (is.nan(calc_tax)) statutory_tax_ratio() else calc_tax,
        tax_rate_source  = if (tax_fallback) "market_statutory_fallback" else "effective_tax",
        net_capex_margin = if(is.nan(calc_net_capex)) NA_real_ else calc_net_capex,
        nwc_margin       = if(is.nan(calc_nwc)) NA_real_ else calc_nwc
      ))
    }
    
    hist_params <- reactiveVal(list(capex_rate = NA, nwc_rate = NA))
    
    # 依 DCF 模式決定各年營收成長率 (%)
    growth_pct_for_year <- function(year_idx) {
      revenue_growth_pct_for_year(
        year_idx = year_idx,
        mode = input_mode(),
        g_est = final_sim_g(),
        g_stage1 = g_stage1(),
        g_stage2 = g_stage2(),
        yr_stage1 = yr_stage1()
      )
    }
    
    # 產生 DCF / 報告用趨勢圖（與 proj_table_data 同一套現金流；FCFE 走既有轉換）
    fcf_plot_obj <- reactive({
      df_proj <- proj_table_data()
      if (is.null(df_proj) || nrow(df_proj) < 1) return(NULL)
      
      tax_use <- tryCatch(suppressWarnings(as.numeric(tax_ratio())[1]), error = function(e) NA_real_)
      latest_fcf <- latest_hist_fcff(
        d_cash_flow(),
        d_is = d_income_statement(),
        tax = if (is.finite(tax_use)) tax_use else NULL
      )
      if (isTRUE(claim_fcfe())) {
        latest_fcf <- fcff_to_fcfe(
          latest_fcf,
          interest_after_tax = fcfe_interest_after_tax(),
          debt0 = fcfe_debt0(),
          g_path = 0
        )[1]
      }
      if (!is.null(input_manual_fcf()) && !is.na(input_manual_fcf())) {
        latest_fcf <- input_manual_fcf()
      }
      current_year <- as.numeric(format(Sys.Date(), "%Y"))
      tag <- cf_tag()
      
      hist_df <- data.frame(
        Year = current_year,
        FCF = safe_num(latest_fcf),
        Type = ui_str("fcf_plot_actual", .fcf_loc()),
        stringsAsFactors = FALSE
      )
      proj_cf <- extract_dcf_claim_series(
        df_proj, claim_val(),
        interest_after_tax = fcfe_interest_after_tax(),
        debt0 = fcfe_debt0(),
        g_path = fcfe_g()
      )
      proj_df <- data.frame(
        Year = (current_year + 1):(current_year + nrow(df_proj)),
        FCF = as.numeric(proj_cf),
        Type = ui_str("fcf_plot_proj", .fcf_loc()),
        stringsAsFactors = FALSE
      )
      df_plot <- rbind(hist_df, proj_df)
      df_plot <- df_plot[!is.na(df_plot$FCF), ]
      if (nrow(df_plot) < 1) return(NULL)
      
      ggplot(df_plot, aes(x = Year, y = FCF, fill = Type)) +
        geom_bar(stat = "identity", alpha = 0.6, width = 0.5) +
        geom_line(color = "gray50", linewidth = 1.2, group = 1) +
        geom_point(aes(color = Type), size = 3) +
        geom_text(aes(label = format_dollar_abbr(FCF)),
                  vjust = -0.5, size = 4, color = "black") +
        scale_color_brewer(palette = "Set1") +
        scale_fill_brewer(palette = "Set1") +
        scale_y_continuous(labels = label_chart_number(prefix = "$")) +
        theme_minimal(base_size = 14) +
        labs(
          title = gsub("{tag}", tag, ui_str("fcf_plot_title", .fcf_loc()), fixed = TRUE),
          x = ui_str("fcf_plot_x", .fcf_loc()),
          y = gsub("{tag}", tag, ui_str("fcf_plot_y", .fcf_loc()), fixed = TRUE)
        ) +
        theme(legend.position = "top", legend.title = element_blank(), plot.title = element_text(face = "bold", size = 16)) +
        expand_limits(y = max(df_plot$FCF, na.rm = TRUE) * 1.2)
    })
    
    # 財報載入時同步歷史 CapEx / NWC 比率（供 FCFF 預測假設參考）
    observeEvent(calc_trigger(), {
      df_is <- d_income_statement()
      df_cf <- d_cash_flow()
      df_bs <- d_balance_sheet()
      if (is.null(df_is) || is.null(df_cf) || is.null(df_bs)) return()
      if (nrow(df_is) == 0 || nrow(df_cf) == 0 || nrow(df_bs) == 0) return()
      params <- extract_dcf_parameters(df_is, df_cf, df_bs)
      hist_params(list(capex_rate = params$net_capex_margin, nwc_rate = params$nwc_margin))
    })

    output$txt_hist_capex <- renderUI({
      params <- hist_params()
      if (is.null(params) || is.na(params$capex_rate)) {
        return(HTML(paste0(
          "<div style='color: gray; font-size: 13px; margin-bottom: 5px;'>",
          htmltools::htmlEscape(ui_str("fcf_hist_waiting", .fcf_loc())),
          "</div>"
        )))
      }
      val <- round(params$capex_rate * 100, 2)
      HTML(paste0(
        "<div style='color: #222222; font-size: 14px; margin-bottom: 5px;'>",
        htmltools::htmlEscape(gsub("{val}", as.character(val), ui_str("fcf_hist_value", .fcf_loc()), fixed = TRUE)),
        "</div>"
      ))
    })

    output$txt_capex_spike_status <- renderUI({
      df_cf <- tryCatch(d_cash_flow(), error = function(e) NULL)
      df_is <- tryCatch(d_income_statement(), error = function(e) NULL)
      if (is.null(df_cf) || is.null(df_is) || nrow(df_cf) < 1 || nrow(df_is) < 1) {
        return(HTML(paste0(
          "<div style='color: gray; font-size: 12px; margin-top: 6px;'>",
          htmltools::htmlEscape(ui_str("fcf_spike_waiting", .fcf_loc())),
          "</div>"
        )))
      }
      cap_hist <- select_clean_metric_row(df_cf, "Capital Expenditure", include_ttm = FALSE)
      if (all(is.na(cap_hist))) {
        cap_hist <- select_clean_metric_row(df_cf, "Capital Expenditures", include_ttm = FALSE)
      }
      rev_hist <- select_clean_metric_row(df_is, "Total Revenue", include_ttm = FALSE)
      settings <- .capex_spike_settings()
      diag <- .capex_spike_diag(abs(cap_hist), rev_hist, settings)
      if (!isTRUE(diag$ok)) {
        return(HTML(paste0(
          "<div style='color: gray; font-size: 12px; margin-top: 6px;'>",
          htmltools::htmlEscape(ui_str("fcf_spike_need", .fcf_loc())),
          "</div>"
        )))
      }
      loc <- .fcf_loc()
      if (!isTRUE(settings$enabled)) {
        off <- gsub("{pct}", sprintf("%.2f", diag$latest_pct), ui_str("fcf_spike_off", loc), fixed = TRUE)
        return(HTML(paste0(
          "<div style='font-size: 12px; color: #555; margin-top: 6px; padding: 8px; background: #f9f9f9; border-left: 3px solid #ccc;'>",
          htmltools::htmlEscape(off),
          "</div>"
        )))
      }
      thr <- settings$mult
      latest_txt <- gsub("{pct}", sprintf("%.2f", diag$latest_pct), ui_str("fcf_spike_latest", loc), fixed = TRUE)
      prior_pct_txt <- if (is.finite(diag$prior_pct)) sprintf("%.2f", diag$prior_pct) else "—"
      prior_txt <- gsub("{n}", as.character(settings$prior_n), ui_str("fcf_spike_prior", loc), fixed = TRUE)
      prior_txt <- gsub("{pct}", prior_pct_txt, prior_txt, fixed = TRUE)
      thr_txt <- gsub("{mult}", as.character(thr), ui_str("fcf_spike_thr", loc), fixed = TRUE)
      outcome <- if (isTRUE(diag$spike)) {
        avg_txt <- gsub("{n}", as.character(settings$avg_n), ui_str("fcf_spike_use_avg", loc), fixed = TRUE)
        avg_txt <- gsub("{pct}", sprintf("%.2f", diag$avg_pct), avg_txt, fixed = TRUE)
        paste0("<span style='color:#d35400;'>", htmltools::htmlEscape(ui_str("fcf_spike_yes", loc)), "</span>; ", htmltools::htmlEscape(avg_txt))
      } else {
        latest_use <- gsub("{pct}", sprintf("%.2f", diag$latest_pct), ui_str("fcf_spike_use_latest", loc), fixed = TRUE)
        paste0("<span style='color:#27ae60;'>", htmltools::htmlEscape(ui_str("fcf_spike_no", loc)), "</span>; ", htmltools::htmlEscape(latest_use))
      }
      HTML(paste0(
        "<div style='font-size: 12px; color: #555; margin-top: 6px; padding: 8px; background: #f9f9f9; border-left: 3px solid #222;'>",
        "<b>", htmltools::htmlEscape(ui_str("fcf_spike_status", loc)), "</b> ",
        htmltools::htmlEscape(latest_txt), "; ",
        htmltools::htmlEscape(prior_txt), "; ",
        htmltools::htmlEscape(thr_txt), " ",
        outcome,
        "</div>"
      ))
    })

    output$txt_hist_nwc <- renderUI({
      params <- hist_params()
      if (is.null(params) || is.na(params$nwc_rate)) {
        return(HTML(paste0(
          "<div style='color: gray; font-size: 13px; margin-bottom: 5px;'>",
          htmltools::htmlEscape(ui_str("fcf_hist_waiting", .fcf_loc())),
          "</div>"
        )))
      }
      val <- round(params$nwc_rate * 100, 2)
      HTML(paste0(
        "<div style='color: #222222; font-size: 14px; margin-bottom: 5px;'>",
        htmltools::htmlEscape(gsub("{val}", as.character(val), ui_str("fcf_hist_value", .fcf_loc()), fixed = TRUE)),
        "</div>"
      ))
    })
    
    # ==========================================
    # 🌟 數據同步引擎：將邏輯抽離為共用函數
    # ==========================================
    do_sync_financials <- function() {
      req(d_cash_flow(), d_income_statement(), d_balance_sheet())
      
      aligned <- align_financial_flows(d_income_statement(), d_cash_flow())
      is_df <- aligned$income
      cf_df <- aligned$cashflow

      rev  <- statement_total_revenue(is_df)
      if (!is.null(shared_bridge)) {
        sb <- tryCatch(shared_bridge(), error = function(e) NULL)
        if (is.list(sb) && is.finite(sb$revenue)) rev <- sb$revenue
      }
      ebit <- select_current_metric(is_df, "Operating Income", "flow")
      tax_exp <- select_current_metric(is_df, "Income Tax Expense", "flow")
      if (is.na(tax_exp)) {
        tax_exp <- select_current_metric(is_df, "Tax Provision", "flow")
      }
      pre_tax <- select_current_metric(is_df, "Pretax Income", "flow")
      
      tax_rate <- if (!is.na(pre_tax) && pre_tax > 0 && !is.na(tax_exp)) max(0, min(tax_exp / pre_tax, 0.5)) else statutory_tax_ratio()
      nopat <- statement_nopat(is_df, tax_fallback = tax_rate)
      
      dep  <- statement_da(cf_df, is_df)
      raw_nwc <- select_current_metric_any(cf_df, NWC_CHANGE_PATTERNS, "flow")
      cap  <- abs(select_current_metric(cf_df, "Capital Expenditure", "flow"))
      if (is.na(cap) || !is.finite(cap)) {
        cap <- abs(select_current_metric(cf_df, "Capital Expenditures", "flow"))
      }
      
      asst <- select_current_metric(d_balance_sheet(), "Total Assets", "stock")
      liab <- select_current_metric(d_balance_sheet(), "Current Liabilities", "stock")
      debt <- select_current_metric(d_balance_sheet(), "Current Debt", "stock")
      
      updateNumericInput(session, "fcf_revenue", value = rev)
      updateNumericInput(session, "fcf_nopat", value = nopat) # 🌟 改為更新 NOPAT
      updateNumericInput(session, "fcf_depreciation", value = dep)
      updateNumericInput(session, "fcf_delta_nwc", value = if(!is.na(raw_nwc)) -raw_nwc else NA_real_)
      updateNumericInput(session, "fcf_capex", value = cap)
      ic_bd <- operating_invested_capital_breakdown(d_balance_sheet())
      ic_sync_meta(list(
        used_nonop_proxy = isTRUE(ic_bd$used_nonop_proxy),
        ok = isTRUE(ic_bd$ok),
        ic = ic_bd$ic
      ))
      updateNumericInput(session, "fcf_invested_capital", value = ic_bd$ic)

      # CapEx／D&A 佔營收：依目前財報重算前瞻 CapEx/Rev（暴衝時改採 N 年均值）。
      # 必須覆寫既有 proj_capex_rate：若僅在欄位空白時寫入，前一檔（如 TSM ~37%）
      # 會黏在 fabless／IC 設計名稱上，看起來像套用晶圓代工產業平均。
      rev_hist <- select_clean_metric_row(is_df, "Total Revenue", include_ttm = FALSE)
      cap_hist <- select_clean_metric_row(cf_df, "Capital Expenditure", include_ttm = FALSE)
      if (all(is.na(cap_hist))) {
        cap_hist <- select_clean_metric_row(cf_df, "Capital Expenditures", include_ttm = FALSE)
      }
      dep_hist <- statement_da_series(cf_df, is_df, include_ttm = FALSE)
      spike_cfg <- .capex_spike_settings()
      avg_dep_m <- avg_ratio_newest(dep_hist, rev_hist, n = 3L)
      sync_cx <- fcf_sync_capex_revenue_margin(abs(cap_hist), rev_hist, spike_cfg)
      if (isTRUE(sync_cx$ok)) {
        updateNumericInput(session, "proj_capex_rate", value = round(sync_cx$pct, 2))
      }
      # D&A 無獨立覆寫欄；以 3 年均值重寫 fcf_depreciation 當最新年明顯偏低於均值（窄 Depreciation）
      if (is.finite(avg_dep_m) && is.finite(rev) && rev > 0 && is.finite(dep)) {
        latest_dep_m <- dep / rev
        if (is.finite(latest_dep_m) && latest_dep_m < 0.75 * avg_dep_m) {
          updateNumericInput(session, "fcf_depreciation", value = avg_dep_m * rev)
        }
      }
    }
    
    output$fcf_ic_proxy_help <- renderUI({
      meta <- ic_sync_meta()
      if (!isTRUE(meta$used_nonop_proxy) || !isTRUE(meta$ok)) return(NULL)
      loc <- tryCatch(ui_locale(), error = function(e) "en")
      tags$p(
        class = "help-block text-warning",
        style = "margin-top: 4px; margin-bottom: 0; font-size: 12px;",
        ui_str("fcf_ic_nonop_proxy_help", loc)
      )
    })

    # 🚀 1. 全自動連動：只要主程式抓到新財報，模擬沙盒直接自動更新！
    observeEvent(d_cash_flow(), {
      do_sync_financials()
    })
    
    # 🔄 2. 手動連動：保留給使用者「玩壞參數」後，想一鍵重置的按鈕
    observeEvent(input$btn_sync_fcf_params, {
      do_sync_financials()
      showNotification(ui_str("fcf_reset_ok", .fcf_loc()), type = "message")
    })
    
    # --- 核心估算邏輯：包含天花板開關 ---
    fcf_estimator_results <- reactive({
      # 🌟 關鍵修正：將原本錯誤殘留的 input$fcf_net_income 替換為最新的 input$fcf_nopat
      req(all(vapply(c("fcf_nopat", "fcf_depreciation", "fcf_delta_nwc", "fcf_capex", "fcf_invested_capital"),
        function(id) is.finite(suppressWarnings(as.numeric(input[[id]])[1])), logical(1))))
      
      nopat <- safe_num(input$fcf_nopat) # 🌟 改為接 NOPAT
      depre <- safe_num(input$fcf_depreciation)
      nwc   <- safe_num(input$fcf_delta_nwc)
      capex <- safe_num(input$fcf_capex)
      ic    <- safe_num(input$fcf_invested_capital)
      
      # 由於 NOPAT 已經直接從 UI 取得，不需再透過 EBIT 推算
      reinvestment <- (capex - depre) + nwc
      
      rr   <- if(nopat > 0) reinvestment / nopat else 0
      roic <- if(ic > 0) nopat / ic else 0
      raw_g <- roic * rr
      
      # 🌟 天花板邏輯切換
      apply_ceiling <- if (!is.null(input$apply_g_ceiling)) input$apply_g_ceiling else TRUE
      g_est <- if (apply_ceiling) max(-0.05, min(raw_g, 0.25)) else max(-0.05, raw_g)
      
      return(list(
        ocf = nopat + depre - nwc, 
        fcf = (nopat + depre - nwc) - capex, 
        g = round(g_est * 100, 2), 
        raw_g = round(raw_g * 100, 2),
        roic = round(roic * 100, 2), 
        rr = round(rr * 100, 2),
        ceiling_on = apply_ceiling
      ))
    })
    
    # 🌟 核心修正：廢除模組內部獨立的選單判斷，強制 100% 聽從主程式 (global_est_g)
    final_sim_g <- reactive({
      current_g <- global_est_g()
      value <- suppressWarnings(as.numeric(current_g)[1])
      if (!is.finite(value)) return(NA_real_)
      value
    })
    
    # --- 渲染成長率細節 (同步顯示主程式傳來的數字) ---
    output$g_result_display <- renderUI({
      g_val <- final_sim_g()
      loc <- tryCatch(ui_locale(), error = function(e) "en")
      
      # 為了保留天花板警告的連動
      res <- fcf_estimator_results()
      hit <- res$raw_g > 25
      
      status_msg <- ""
      # 如果主程式傳來的數值剛好是基本面推估值，才顯示防呆警告
      if (g_val == res$g && hit && res$ceiling_on) {
        status_msg <- paste0(
          "<div style='color: #d9534f; font-weight: bold; font-size: 12px; margin-top: 5px;'>",
          htmltools::htmlEscape(ui_str("fcf_g_capped", loc)),
          "</div>"
        )
      } else if (g_val == res$raw_g && hit && !res$ceiling_on) {
        status_msg <- paste0(
          "<div style='color: #8e44ad; font-weight: bold; font-size: 12px; margin-top: 5px;'>",
          htmltools::htmlEscape(ui_str("fcf_g_ceiling_off", loc)),
          "</div>"
        )
      }
      g_txt <- if (is.finite(g_val)) sprintf("%.2f", g_val) else "N/A"
      HTML(paste0(
        "<div style='font-size: 15px; color: #2c3e50;'>",
        htmltools::htmlEscape(sprintf(ui_str("fcf_g_applied", loc), g_txt)),
        "</div>",
        status_msg
      ))
    })
    
    # ==========================================
    # 營收佔比法動態預測矩陣
    # ==========================================
    proj_table_data <- reactive({
      req(input_years())
      n_years <- as.numeric(input_years()) 
      
      base_rev       <- suppressWarnings(as.numeric(input$fcf_revenue)[1])
      if (!is.null(shared_bridge)) {
        sb_rev <- tryCatch(shared_bridge(), error = function(e) NULL)
        if (is.list(sb_rev) && is.finite(sb_rev$revenue)) base_rev <- sb_rev$revenue
      }
      base_nopat     <- suppressWarnings(as.numeric(input$fcf_nopat)[1])
      base_depre     <- suppressWarnings(as.numeric(input$fcf_depreciation)[1])
      base_capex     <- suppressWarnings(as.numeric(input$fcf_capex)[1])
      base_delta_nwc <- suppressWarnings(as.numeric(input$fcf_delta_nwc)[1])

      if (!all(is.finite(c(base_rev, base_nopat, base_depre, base_capex, base_delta_nwc))) || base_rev <= 0) return(NULL)
      
      nopat_margin     <- if(base_rev == 0) 0 else base_nopat / base_rev
      depre_margin     <- if(base_rev == 0) 0 else base_depre / base_rev

      # 前瞻比率優先：模組內手動覆寫 → 3 年均值（抗單年 CapEx 暴衝）→ 當期絕對金額／營收
      user_capex_pct <- suppressWarnings(as.numeric(input$proj_capex_rate)[1])
      user_nwc_pct   <- suppressWarnings(as.numeric(input$proj_nwc_rate)[1])
      hist_cap_m <- NA_real_
      hist_dep_m <- NA_real_
      tryCatch({
        rev_h <- select_clean_metric_row(d_income_statement(), "Total Revenue", include_ttm = FALSE)
        cap_h <- select_clean_metric_row(d_cash_flow(), "Capital Expenditure", include_ttm = FALSE)
        if (all(is.na(cap_h))) {
          cap_h <- select_clean_metric_row(d_cash_flow(), "Capital Expenditures", include_ttm = FALSE)
        }
        dep_h <- statement_da_series(d_cash_flow(), d_income_statement(), include_ttm = FALSE)
        spike_cfg <- .capex_spike_settings()
        hist_cap_m <- avg_ratio_newest(abs(cap_h), rev_h, n = spike_cfg$avg_n)
        hist_dep_m <- avg_ratio_newest(dep_h, rev_h, n = 3L)
      }, error = function(e) NULL)

      latest_cap_m <- if (base_rev == 0) NA_real_ else base_capex / base_rev
      spike_cfg <- .capex_spike_settings()
      diag <- tryCatch(
        .capex_spike_diag(
          abs(select_clean_metric_row(d_cash_flow(), "Capital Expenditure", include_ttm = FALSE)),
          select_clean_metric_row(d_income_statement(), "Total Revenue", include_ttm = FALSE),
          spike_cfg
        ),
        error = function(e) list(spike = FALSE, margin = latest_cap_m)
      )
      if (is.finite(user_capex_pct)) {
        capex_margin <- user_capex_pct / 100
      } else if (isTRUE(diag$use_avg) && is.finite(hist_cap_m)) {
        capex_margin <- hist_cap_m
      } else if (is.finite(hist_cap_m) && (!is.finite(latest_cap_m) || latest_cap_m <= 0)) {
        capex_margin <- hist_cap_m
      } else if (base_rev == 0) {
        capex_margin <- 0
      } else if (is.finite(diag$margin)) {
        capex_margin <- diag$margin
      } else {
        capex_margin <- latest_cap_m
      }

      # D&A：若當期窄科目明顯偏低於 3 年均值，投影用均值
      if (is.finite(hist_dep_m) && base_rev > 0) {
        latest_dep_m <- base_depre / base_rev
        if (!is.finite(latest_dep_m) || latest_dep_m < 0.75 * hist_dep_m) {
          depre_margin <- hist_dep_m
        }
      }

      delta_nwc_margin <- if (is.finite(user_nwc_pct)) {
        user_nwc_pct / 100
      } else if (base_rev == 0) {
        0
      } else {
        base_delta_nwc / base_rev
      }
      
      df <- data.frame(
        Year = paste0("Year ", 1:n_years),
        Revenue = numeric(n_years),
        NOPAT = numeric(n_years),
        Depreciation = numeric(n_years),
        CapEx = numeric(n_years),
        Delta_NWC = numeric(n_years),
        FCFF = numeric(n_years)
      )
      
      if (!identical(input_mode(), "two_stage") && !is.finite(final_sim_g())) return(NULL)
      g_path <- vapply(seq_len(n_years), growth_pct_for_year, numeric(1))
      if (any(!is.finite(g_path))) return(NULL)
      fade_on <- isTRUE(input$nopat_fade_on)
      fade_term <- suppressWarnings(as.numeric(input$nopat_fade_terminal)[1]) / 100
      margin_path <- if (isTRUE(fade_on) && is.finite(fade_term)) {
        nopat_margin_path(nopat_margin, fade_term, n_years)
      } else {
        rep(nopat_margin, n_years)
      }

      for(i in 1:n_years) {
        g_rev_rate <- g_path[i] / 100
        if (i == 1) {
          df$Revenue[i] <- base_rev * (1 + g_rev_rate)
        } else {
          df$Revenue[i] <- df$Revenue[i - 1] * (1 + g_rev_rate)
        }
        df$NOPAT[i]        <- df$Revenue[i] * margin_path[i]
        df$Depreciation[i] <- df$Revenue[i] * depre_margin
        df$CapEx[i]        <- df$Revenue[i] * capex_margin
        if (i == 1) {
          df$Delta_NWC[i] <- (df$Revenue[i] - base_rev) * delta_nwc_margin
        } else {
          df$Delta_NWC[i] <- (df$Revenue[i] - df$Revenue[i - 1]) * delta_nwc_margin
        }
        df$FCFF[i] <- df$NOPAT[i] + df$Depreciation[i] - df$CapEx[i] - df$Delta_NWC[i]
      }
      
      return(df)
    })
    
    # --- 渲染 UI 元件 ---
    output$vbx_est_ocf <- renderValueBox({
      res <- fcf_estimator_results()
      valueBox(format_dollar_abbr(res$ocf), ui_str("fcf_vbx_ocf", .fcf_loc()), icon = icon("money-bill-wave"), color = "teal")
    })
    
    output$vbx_est_fcf <- renderValueBox({
      res <- fcf_estimator_results()
      disp <- res$fcf
      if (isTRUE(claim_fcfe())) {
        g <- suppressWarnings(as.numeric(fcfe_g())[1])
        if (!is.finite(g)) g <- 0
        iat <- suppressWarnings(as.numeric(fcfe_interest_after_tax())[1])
        if (!is.finite(iat)) iat <- 0
        debt <- suppressWarnings(as.numeric(fcfe_debt0())[1])
        if (!is.finite(debt) || debt < 0) debt <- 0
        disp <- res$fcf - iat + g * debt
      }
      color <- if (is.finite(disp) && disp > 0) "green" else "red"
      valueBox(format_dollar_abbr(disp), cf_full(), icon = icon("piggy-bank"), color = color)
    })
    
    output$vbx_est_g_fund <- renderValueBox({
      g_val <- final_sim_g()
      method <- as.character(global_g_method() %||% "")
      method_label <- switch(
        method,
        "fundamental" = ui_str("fcf_g_fund", .fcf_loc()),
        "cagr" = ui_str("fcf_g_cagr_lab", .fcf_loc()),
        "mean" = ui_str("fcf_g_mean_lab", .fcf_loc()),
        "median" = ui_str("fcf_g_median_lab", .fcf_loc()),
        "last_year" = ui_str("fcf_g_last_lab", .fcf_loc()),
        "custom" = ui_str("fcf_g_custom_lab", .fcf_loc()),
        ui_str("fcf_g_est_lab", .fcf_loc())
      )
      res <- fcf_estimator_results()
      subtitle_html <- method_label
      if (identical(method, "fundamental") && isTRUE(res$ceiling_on) && isTRUE(res$raw_g > 25)) {
        subtitle_html <- HTML(paste0(
          method_label,
          " <span style='color:#ffcccc;font-size:12px;font-weight:bold;'>",
          htmltools::htmlEscape(ui_str("fcf_g_capped_note", .fcf_loc())),
          "</span>"
        ))
      }
      valueBox(
        paste0(round(as.numeric(g_val), 2), " %"),
        subtitle_html,
        icon = icon("chart-line"),
        color = "purple"
      )
    })
    
    output$title_dynamic_years <- renderUI({
      title_txt <- ui_str("fcf_future_title", .fcf_loc())
      title_txt <- gsub("{n}", as.character(input_years()), title_txt, fixed = TRUE)
      title_txt <- gsub("{cf}", cf_full(), title_txt, fixed = TRUE)
      h4(tags$b(title_txt))
    })
    
    output$tbl_fcf_projection <- DT::renderDataTable({
      df <- proj_table_data()
      if (isTRUE(claim_fcfe())) {
        comp <- fcff_to_fcfe_components(
          df$FCFF,
          interest_after_tax = fcfe_interest_after_tax(),
          debt0 = fcfe_debt0(),
          g_path = fcfe_g()
        )
        out <- cbind(
          df[, c("Year", "Revenue", "NOPAT", "Depreciation", "CapEx", "Delta_NWC"), drop = FALSE],
          InterestAfterTax = comp$InterestAfterTax,
          NetBorrowing = comp$NetBorrowing,
          FCFE = comp$FCFE
        )
        loc <- .fcf_loc()
        colnames(out) <- c(
          ui_str("fcf_col_year", loc), ui_str("fcf_col_rev", loc), ui_str("fcf_col_nopat", loc),
          ui_str("fcf_col_da", loc), ui_str("fcf_col_capex", loc), ui_str("fcf_col_nwc", loc),
          ui_str("fcf_col_iat", loc), ui_str("fcf_col_nb", loc), ui_str("fcf_col_fcfe", loc)
        )
        highlight <- ui_str("fcf_col_fcfe", loc)
        curr_cols <- 2:9
      } else {
        out <- df
        loc <- .fcf_loc()
        colnames(out) <- c(
          ui_str("fcf_col_year", loc), ui_str("fcf_col_rev", loc), ui_str("fcf_col_nopat", loc),
          ui_str("fcf_col_da", loc), ui_str("fcf_col_capex", loc), ui_str("fcf_col_nwc", loc),
          ui_str("fcf_col_fcff", loc)
        )
        highlight <- ui_str("fcf_col_fcff", loc)
        curr_cols <- 2:7
      }
      
      DT::datatable(out, 
                    options = list(
                      dom = 't', 
                      ordering = FALSE,
                      scrollX = TRUE,
                      columnDefs = list(list(className = 'dt-center', targets = "_all"))
                    ),
                    rownames = FALSE,
                    class = 'cell-border stripe hover') %>%
        DT::formatCurrency(columns = curr_cols, currency = dt_currency_symbol(), digits = 2) %>%
        DT::formatStyle(highlight, backgroundColor = '#e8f4f8', fontWeight = 'bold')
    })
    
    # 🌟 動態偵測缺失值
    output$alert_missing_values <- renderUI({
      ui_missing_data_alert(
        check_list = stats::setNames(
          list(
            input$fcf_revenue, input$fcf_nopat, input$fcf_depreciation,
            input$fcf_capex, input$fcf_delta_nwc, input$fcf_invested_capital
          ),
          c(
            ui_str("fcf_miss_rev", .fcf_loc()), ui_str("fcf_miss_nopat", .fcf_loc()),
            ui_str("fcf_miss_da", .fcf_loc()), ui_str("fcf_miss_capex", .fcf_loc()),
            ui_str("fcf_miss_nwc", .fcf_loc()), ui_str("fcf_miss_ic", .fcf_loc())
          )
        ),
        fallback_msg = ui_str("param_missing_body", .fcf_loc()),
        locale = .fcf_loc()
      )
    })
    
    # 渲染圖表 (對應 UI 的 mod_fcf-fcf_plot；明細見 tbl_fcf_projection)
    output$fcf_plot <- renderPlot({
      req(fcf_plot_obj())
      fcf_plot_obj()
    })
    
    # ==========================================
    # 📤 匯出資料給其他模組與主程式
    # ==========================================
    return(list(
      source_ready  = .echo_guard$ready,
      df_fcf        = reactive({ proj_table_data() }), 
      hist_params   = reactive({ hist_params() }),
      fcf_plot_obj  = fcf_plot_obj,
      applied_g = reactive({ final_sim_g() })
    ))
  })
}
