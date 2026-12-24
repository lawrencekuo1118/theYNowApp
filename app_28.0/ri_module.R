# ==========================================
# ri_module.R - Residual Income Model (enhanced)
# 金融股／重資產／負 FCFF 但帳面淨值具參考性之企業
# ==========================================
# Engine helpers are pure (no Shiny) so sensitivity can recompute every cell.
# Module return contract preserved: list(ri_price = reactive(...))
# ==========================================

# ---------- pure helpers ----------

.ri_clip <- function(x, lo, hi) {
  x <- suppressWarnings(as.numeric(x)[1])
  if (!is.finite(x)) return(NA_real_)
  max(lo, min(hi, x))
}

#' Industry average ROE (%) from `industry_standards` band (midpoint).
.industry_roe_pct <- function(industry_key) {
  if (is.null(industry_key) || !nzchar(as.character(industry_key)[1])) return(NA_real_)
  if (!exists("industry_standards", inherits = TRUE)) return(NA_real_)
  std <- industry_standards[[as.character(industry_key)[1]]]
  if (is.null(std) || is.null(std$roe)) return(NA_real_)
  roe <- suppressWarnings(as.numeric(std$roe))
  roe <- roe[is.finite(roe)]
  if (length(roe) < 1L) return(NA_real_)
  # Prefer explicit mid (3rd element) when present; else midpoint of band
  if (length(roe) >= 3L) roe[3L] else mean(roe)
}

#' Build ROE path (decimal) for n forecast years.
#' @param method one of constant|linear|industry|custom
#' @param roe_start / roe_terminal / roe_industry in decimal
#' @param custom_vec optional numeric vector (decimal); recycled/truncated to n
build_roe_path <- function(method = "constant",
                           n = 5,
                           roe_start = 0.15,
                           roe_terminal = 0.12,
                           roe_industry = 0.12,
                           custom_vec = NULL) {
  n <- max(1L, as.integer(n)[1])
  method <- match.arg(method, c("constant", "linear", "industry", "custom"))
  roe_start <- as.numeric(roe_start)[1]
  if (!is.finite(roe_start)) roe_start <- 0.15

  if (method == "constant") {
    return(rep(roe_start, n))
  }
  if (method == "linear") {
    rt <- as.numeric(roe_terminal)[1]
    if (!is.finite(rt)) rt <- roe_start
    if (n == 1L) return(roe_start)
    return(as.numeric(seq(roe_start, rt, length.out = n)))
  }
  if (method == "industry") {
    ri <- as.numeric(roe_industry)[1]
    if (!is.finite(ri)) ri <- 0.12
    if (n == 1L) return(roe_start)
    return(as.numeric(seq(roe_start, ri, length.out = n)))
  }
  # custom
  v <- suppressWarnings(as.numeric(custom_vec))
  v <- v[is.finite(v)]
  if (length(v) < 1L) v <- roe_start
  if (length(v) < n) v <- c(v, rep(utils::tail(v, 1), n - length(v)))
  if (length(v) > n) v <- v[seq_len(n)]
  as.numeric(v)
}

#' Core RI valuation (per-share).
#' @return list with status, components, forecast df, warnings
compute_ri_valuation <- function(b0,
                                 ke,
                                 g,
                                 n,
                                 payout,
                                 roe_path,
                                 validate = TRUE,
                                 locale = "en") {
  b0 <- suppressWarnings(as.numeric(b0)[1])
  ke <- suppressWarnings(as.numeric(ke)[1])
  g <- suppressWarnings(as.numeric(g)[1])
  n <- max(1L, as.integer(n)[1])
  payout <- suppressWarnings(as.numeric(payout)[1])
  if (!is.finite(payout)) {
    return(list(status = "error", message = if (exists("ui_str", mode = "function")) ui_str("ri_missing_payout", locale) else "Payout is missing.", warnings = character(0)))
  }
  payout <- max(0, min(1, payout))

  warnings <- character(0)
  if (!is.finite(b0)) {
    msg <- if (exists("ui_str", mode = "function")) ui_str("ri_err_b0", locale) else "B0 is invalid; RI cannot be computed."
    return(list(status = "error", message = msg, warnings = warnings))
  }
  if (validate && b0 <= 0) {
    warnings <- c(warnings, if (exists("ui_str", mode = "function")) ui_str("ri_warn_b0_neg", locale) else "Book value B0 ≤ 0: the RI model may be unreliable.")
  }
  if (!is.finite(ke) || !is.finite(g)) {
    msg <- if (exists("ui_str", mode = "function")) ui_str("ri_err_ke_g", locale) else "Ke or g is invalid."
    return(list(status = "error", message = msg, warnings = warnings))
  }
  if (g >= ke) {
    msg <- if (exists("ui_str", mode = "function")) ui_str("ri_err_g_ge_ke", locale) else "Cannot compute: perpetual growth g must be strictly less than cost of equity Ke (g ≥ Ke)."
    return(list(
      status = "error",
      message = msg,
      warnings = warnings
    ))
  }

  roe_path <- as.numeric(roe_path)
  if (length(roe_path) != n || any(!is.finite(roe_path))) {
    msg <- if (exists("ui_str", mode = "function")) ui_str("ri_err_roe_path", locale) else "ROE path length / values are invalid."
    return(list(status = "error", message = msg, warnings = warnings))
  }
  if (any(roe_path < ke)) {
    warnings <- c(warnings, if (exists("ui_str", mode = "function")) ui_str("ri_warn_roe_lt_ke", locale) else "Some years have ROE < Ke: residual income will be negative (value impairment).")
  }

  df <- data.frame(
    Year = seq_len(n),
    Beg_BV = numeric(n),
    ROE = roe_path,
    Net_Income = numeric(n),
    Dividend = numeric(n),
    End_BV = numeric(n),
    RI = numeric(n),
    PV_RI = numeric(n),
    stringsAsFactors = FALSE
  )

  curr_bv <- b0
  for (i in seq_len(n)) {
    roe_i <- roe_path[i]
    ni <- curr_bv * roe_i
    dps <- ni * payout
    ri <- (roe_i - ke) * curr_bv
    pv <- ri / ((1 + ke)^i)
    end_bv <- curr_bv + ni - dps

    df$Beg_BV[i] <- curr_bv
    df$Net_Income[i] <- ni
    df$Dividend[i] <- dps
    df$End_BV[i] <- end_bv
    df$RI[i] <- ri
    df$PV_RI[i] <- pv
    curr_bv <- end_bv
  }

  pv_ri <- sum(df$PV_RI)
  # Terminal: next year's RI grows at g in perpetuity, discounted n years
  ri_next <- df$RI[n] * (1 + g)
  tv_ri <- ri_next / (ke - g)
  pv_terminal <- tv_ri / ((1 + ke)^n)
  intrinsic <- b0 + pv_ri + pv_terminal
  tv_ratio <- if (is.finite(intrinsic) && abs(intrinsic) > 1e-12) {
    pv_terminal / intrinsic
  } else {
    NA_real_
  }

  list(
    status = "success",
    message = NULL,
    warnings = warnings,
    b0 = b0,
    ke = ke,
    g = g,
    n = n,
    payout = payout,
    pv_ri = pv_ri,
    pv_terminal = pv_terminal,
    tv_ri_undiscounted = tv_ri,
    intrinsic = intrinsic,
    tv_ratio = tv_ratio,
    df = df
  )
}

#' Canonical RI value from formula parameters only (unit B0).
#' Independent of ticker price, shares, and book-value dollars. Rates are decimals.
.ri_formula_v <- function(b0 = 1, ke, g, n, payout, roe_path) {
  cell <- compute_ri_valuation(
    b0 = b0, ke = ke, g = g, n = n, payout = payout,
    roe_path = roe_path, validate = FALSE
  )
  if (identical(cell$status, "success")) cell$intrinsic else NA_real_
}

.parse_roe_pct_vector <- function(txt) {
  if (is.null(txt) || !nzchar(as.character(txt)[1])) return(numeric(0))
  parts <- unlist(strsplit(as.character(txt)[1], "[,;\\s]+"))
  suppressWarnings(as.numeric(parts)) / 100
}

# ==========================================
# UI
# ==========================================

#' Left companion on RI → Ke. Same role as DDM → Ke bridge box.
ri_ke_bridge_settings_ui <- function(width = 6) {
  box(
    width = width,
    h4("Ke and RI", id = "ynow_ri_ke_bridge_title"),
    tags$p(
      id = "ynow_ri_ke_bridge_help",
      style = "margin:0 0 10px 0;color:#666;font-size:12px;line-height:1.55;",
      paste0(
        "RI discounts residual income at equity cost Ke. ",
        "When \"Use estimated Ke\" is checked, Ke follows CAPM; uncheck to type a Ke override. ",
        "Choose the β source on the BETA block above SENSITIVITY."
      )
    ),
    tags$div(
      style = "padding:8px;border-left:4px solid #222222;background:#f5f5f5;font-size:13px;margin-bottom:10px;",
      tags$b("CAPM："), " Ke = Rf + β × (Rm − Rf)",
      tags$br(),
      tags$span(style = "color:#666;font-size:12px;", "ERP = Rm − Rf (equity risk premium)")
    ),
    htmlOutput("ri_ke_bridge_status")
  )
}

.ri_capm_beta_settings_ui <- function(...) {
  if (exists("capm_beta_settings_ui", mode = "function", inherits = TRUE)) {
    capm_beta_settings_ui(...)
  } else {
    tags$div(id = "ri_capm_settings_missing")
  }
}

ri_module_shell_ui <- function(id) {
  ns <- NS(id)
  roe0 <- APP_DEFAULTS$ri_roe %||% 15
  n0 <- APP_DEFAULTS$ri_years %||% 5
  tabBox(
    title = "RESIDUAL INCOME", width = "auto",
    tabPanel(
      "RI Overview", value = "ri_overview", icon = icon("gem"),
      fluidRow(
        class = "ynow-model-kpi-row",
        column(3, class = "ynow-model-kpi-result ynow-model-kpi-outline", `data-ynow-lock` = "output:ri_fair_value", valueBoxOutput(ns("vbx_ri_fv"), width = 12)),
        column(3, class = "ynow-model-kpi-tone-2", valueBoxOutput(ns("vbx_ri_b0"), width = 12)),
        column(3, class = "ynow-model-kpi-tone-3", valueBoxOutput(ns("vbx_ri_pv"), width = 12)),
        column(3, class = "ynow-model-kpi-tone-4", valueBoxOutput(ns("vbx_ri_tv"), width = 12))
      ),
      uiOutput(ns("value_why")),
      fluidRow(
        div(
          id = ns("ynow_ri_formula_banner"),
          ui_i18n("ri_formula_banner"),
          style = paste(
            "font-size: 16px; font-weight: bold; color: #2C3E50; text-align: center;",
            "margin-bottom: 12px; padding: 10px; background-color: #F2F4F4; border-radius: 8px;"
          )
        )
      ),
      fluidRow(
        column(
          12,
          ynow_calc_reset_row(
            ynow_calc_btn(ns("btn_calc_ri"), ui_i18n("btn_calc_ri")),
            ynow_reset_defaults_btn(ns("btn_reset_ri_params"))
          ),
          tags$p(
            id = ns("ynow_ri_calc_hint"),
            style = "margin: 8px 0 12px 0; color: #666; font-size: 12px;",
            ui_i18n("ri_calc_hint")
          ),
          uiOutput(ns("ui_ri_source_notes")),
          uiOutput(ns("ui_ri_warnings")),
          uiOutput(ns("ui_ri_breakdown"))
        )
      ),
      fluidRow(
        box(
          title = ui_i18n("ri_waterfall_title"), width = 12, status = "success", solidHeader = TRUE,
          plotlyOutput(ns("plt_ri_waterfall"), height = "360px") %>% withSpinner()
        )
      ),
      fluidRow(
        box(
          title = ui_i18n("ri_trajectory_title"), width = 12, status = "info", solidHeader = TRUE,
          plotOutput(ns("plt_ri_trajectory"), height = "320px")
        )
      ),
      fluidRow(
        box(
          title = tagList(icon("table"), ui_i18n("ri_forecast_title")),
          width = 12, status = "primary", solidHeader = TRUE,
          collapsible = TRUE, collapsed = FALSE,
          div(
            style = "width: 100%; overflow-x: auto;",
            DT::dataTableOutput(ns("tbl_ri_details"))
          )
        )
      )
    ),
    tabPanel(
      "RI Settings", icon = icon("cogs"),
      h4(tags$b(ui_i18n("ri_b0_title"))),
      fluidRow(
        div(
          ui_i18n("ri_b0_formula"),
          style = paste(
            "font-size: 15px; font-weight: bold; color: #2C3E50; text-align: center;",
            "margin-bottom: 12px; padding: 10px; background-color: #F8F9F9;",
            "border-left: 4px solid #1a1a1a; border-radius: 4px;"
          )
        )
      ),
      fluidRow(
        column(4, numericInput(ns("b0"), ui_i18n("ri_b0_label"), value = NA, step = 0.5)),
        column(
          8, br(),
          actionButton(
            ns("btn_sync_b0"), ui_i18n("ri_sync_b0"),
            icon = icon("sync"), class = "btn-sm",
            style = "background-color: #1a1a1a; color: white; border: none; padding: 8px 15px; font-weight: bold; border-radius: 5px; margin-top: 5px;"
          )
        )
      ),
      hr(style = "border-top: 1px solid #BDC3C7;"),
      h4(tags$b(ui_i18n("ri_params_title"))),
      fluidRow(
        column(4, numericInput(ns("ri_years"), ui_i18n("ri_years_label"), value = n0, min = 1, max = 15, step = 1)),
        column(4, numericInput(ns("ri_g"), ui_i18n("ri_g_label"), value = APP_DEFAULTS$sgr %||% 2.0, step = 0.1))
      ),
      fluidRow(
        column(6, numericInput(ns("ri_roe"), ui_i18n("ri_roe_label"), value = roe0, step = 0.1)),
        column(6, numericInput(ns("ri_payout"), ui_i18n("ri_payout_label"), value = APP_DEFAULTS$ri_payout %||% 40.0, step = 1))
      ),
      uiOutput(ns("ui_ri_param_sources")),
      hr(style = "border-top: 1px solid #BDC3C7;"),
      h4(tags$b(ui_i18n("ri_roe_method_title"))),
      fluidRow(
        column(
          6,
          selectInput(
            ns("roe_method"), ui_i18n("ri_roe_method_label"),
            choices = c(
              "Constant ROE" = "constant",
              "Linear fade" = "linear",
              "Industry fade" = "industry",
              "Custom vector" = "custom"
            ),
            selected = APP_DEFAULTS$roe_method %||% "constant"
          )
        ),
        column(6, uiOutput(ns("ui_roe_path_preview")))
      ),
      # Always in the document so Lite can read them before this tab opens.
      # conditionalPanel hides the unused method. It does not remove the node.
      conditionalPanel(
        condition = sprintf("input['%s'] == 'linear'", ns("roe_method")),
        fluidRow(
          column(4, numericInput(
            ns("roe_terminal"), ui_i18n("ri_roe_terminal"),
            value = max(5, roe0 - 8), step = 0.1
          )),
          column(8, helpText(ui_i18n("ri_roe_linear_help")))
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'industry'", ns("roe_method")),
        fluidRow(
          column(4, numericInput(ns("roe_industry"), ui_i18n("ri_roe_industry_label"), value = 12, step = 0.1)),
          column(8, helpText(ui_i18n("ri_roe_industry_help")))
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'custom'", ns("roe_method")),
        fluidRow(
          column(
            12,
            textInput(
              ns("roe_custom_txt"),
              ui_i18n("ri_roe_custom_label"),
              value = paste(round(rep(roe0, n0), 1), collapse = ", ")
            ),
            helpText(ui_i18n("ri_roe_custom_help"))
          )
        )
      ),
      uiOutput(ns("ui_roe_method_params")),
      fluidRow(
        column(
          12,
          tags$p(
            id = ns("ynow_ri_settings_recalc_hint"),
            style = "margin-top: 10px; color: #7f8c8d; font-size: 12px;",
            ui_i18n("ri_settings_recalc_hint")
          )
        )
      )
    ),
    tabPanel(
      "Ke",
      icon = icon("balance-scale"),
      uiOutput("ri_ke_tab_note"),
      fluidRow(
        infoBoxOutput("ibx_ri_ke", width = 4),
        infoBoxOutput("ibx_ri_beta", width = 4),
        infoBoxOutput("ibx_ri_erp", width = 4)
      ),
      div(
        id = "ynow_ri_ke_formula_banner",
        "Ke = Rf + β × (Rm − Rf)",
        style = "font-size: 18px; font-weight: bold; color: #2C3E50; text-align: center; margin-bottom: 15px; padding: 10px; background-color: #F2F4F4; border-radius: 8px;"
      ),
      fluidRow(
        box(
          width = 12,
          h4("Ke Estimate", id = "ynow_ri_ke_box_title"),
          fluidRow(
            column(
              4,
              numericInput(
                ns("ri_ke"), ui_i18n("ri_ke_label"),
                value = APP_DEFAULTS$ddm_ke %||% 8.0, min = 0, step = 0.01
              )
            ),
            column(
              4,
              tags$div(
                style = "margin-top: 25px;",
                htmlOutput("ri_ke_erp_summary")
              )
            ),
            column(
              4,
              tags$div(
                style = "margin-top: 25px;",
                htmlOutput("ri_ke_source_chip")
              )
            )
          ),
          checkboxInput(
            "ri_use_estimated_re",
            tags$span(
              id = "ynow_ri_use_estimated_ke_label",
              "Use estimated Ke (from CAPM)"
            ),
            value = isTRUE(APP_DEFAULTS$use_est_re)
          ),
          tags$p(
            id = "ynow_ri_ke_help",
            style = "margin:0 0 8px 0;color:#666;font-size:12px;",
            paste0(
              "Ke = Rf + β × (Rm − Rf). When \"Use estimated Ke\" is checked, Ke follows CAPM; ",
              "uncheck to override manually."
            )
          ),
          actionButton("calc_ri_ke", "Calculate Ke (CAPM)", class = "btn-primary"),
          tags$br(), htmlOutput("ri_beta_ke_status")
        )
      ),
      fluidRow(
        ri_ke_bridge_settings_ui(width = 6),
        .ri_capm_beta_settings_ui(
          title = "CAPM Estimate Ke",
          calc_id = "calc_ri_capm",
          result_id = "ri_capm_result",
          width = 6,
          id_prefix = "ri_",
          box_title_id = "ynow_ri_capm_box_title",
          sync_label_id = "ynow_ri_sync_gs_beta_label",
          rf_note_id = "ri_capm_rf_source_note",
          btn_label = "Estimate Ke (CAPM)"
        )
      )
    )
  )
}

ri_module_body_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # Slot sits immediately above RI sensitivity; ynow_ui parks the shared BETA block.
    tags$div(
      id = "ynow_beta_slot_ri_calculator",
      class = "ynow-beta-above-sensitivity-slot",
      `data-ynow-beta-slot` = "ri_calculator"
    ),
    tabBox(
      title = "RESIDUAL INCOME", width = "auto",
      tabPanel(
        "Sensitivity Analysis", icon = icon("th"),
        fluidRow(
          box(
            title = ui_i18n("sens_heatmap_title_ri"),
            width = 12, status = "info", solidHeader = TRUE,
            helpText(ui_i18n("ri_sens_heatmap_help")),
            plotlyOutput(ns("plt_ri_heatmap"), height = "420px") %>% withSpinner()
          )
        ),
        fluidRow(
          box(
            title = ui_i18n("sens_numeric_table_summary"),
            width = 12, status = "primary", solidHeader = TRUE,
            helpText(ui_i18n("ri_sens_table_help")),
            DT::dataTableOutput(ns("tbl_ri_sensitivity"))
          )
        )
      )
    ),
    .model_param_sensitivity_box(
      ui_i18n("ri_formula_contrib_title"),
      ns("param_sensitivity_table")
    )
  )
}

ri_module_ui <- function(id) {
  .ynow_wave2_tab_item("ri_calculator")
}

# ==========================================
# Server
# ==========================================
ri_module_server <- function(id, d_income_statement, d_balance_sheet, d_cash_flow, global_re,
                             global_g = reactive(NULL),
                             industry_choice = reactive(NULL),
                             current_price = reactive(NA),
                             market_cap = reactive(NA),
                             quote_price = reactive(NA),
                             current_ticker = reactive(""),
                             quote_currency = reactive(NA),
                             financial_currency = reactive(NA),
                             capm_rf = reactive(NA),
                             capm_beta = reactive(NA),
                             capm_rm = reactive(NA),
                             use_estimated_re = reactive(FALSE),
                             ri_use_estimated_ke = reactive(TRUE),
                             auto_calc_pulse = reactive(0L),
                             ui_locale = reactive("zh-TW"), integrity_ready = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {
    .echo_guard <- ynow_input_echo_guard(input, session, current_ticker, c("b0", "ri_roe", "ri_payout"))
    updateNumericInput <- .echo_guard$update

    ns <- session$ns

    .loc <- function() {
      tryCatch(normalize_ui_locale(ui_locale()), error = function(e) "zh-TW")
    }
    observeEvent(ui_locale(), {
      loc <- .loc()
      sel <- isolate(input$roe_method) %||% (APP_DEFAULTS$roe_method %||% "constant")
      updateSelectInput(
        session, "roe_method",
        label = ui_str("ri_roe_method_label", loc),
        choices = stats::setNames(
          c("constant", "linear", "industry", "custom"),
          c(
            ui_str("ri_roe_constant", loc),
            ui_str("ri_roe_linear", loc),
            ui_str("ri_roe_industry", loc),
            ui_str("ri_roe_custom", loc)
          )
        ),
        selected = sel
      )
    }, ignoreInit = FALSE)

    industry_roe_pct <- reactive({
      v <- .industry_roe_pct(industry_choice())
      if (is.finite(v)) round(v, 2) else 12
    })

    .ri_resolve_shares <- function(df_bs) {
      raw_shares <- select_current_metric(
        df_bs, "Ordinary Shares Number|Share Issued|Total Shares Outstanding", "stock"
      )
      px <- suppressWarnings(as.numeric(quote_price())[1])
      if (!is.finite(px) || px <= 0) {
        px <- suppressWarnings(as.numeric(current_price())[1])
      }
      mcap <- suppressWarnings(as.numeric(market_cap())[1])
      tk <- tryCatch(current_ticker(), error = function(e) "")
      q_ccy <- tryCatch(quote_currency(), error = function(e) NULL)
      f_ccy <- tryCatch(financial_currency(), error = function(e) NULL)
      sh <- resolve_shares_for_price(
        raw_shares,
        price = px,
        market_cap = mcap,
        ticker = tk,
        quote_currency = q_ccy,
        financial_currency = f_ccy,
        locale = .loc()
      )
      if (shares_auto_adjust_method(sh$method) && is.finite(sh$shares) && sh$shares > 0) {
        return(list(shares = sh$shares, method = sh$method))
      }
      f_eff <- infer_statement_currency(f_ccy, q_ccy, sh$method)
      if (isTRUE(adr_conversion_required(f_eff, q_ccy, sh$method)) ||
          isTRUE(fx_conversion_required(f_eff, q_ccy))) {
        return(list(shares = NA_real_, method = "none"))
      }
      if (is.finite(raw_shares) && raw_shares > 0) {
        return(list(shares = raw_shares, method = "balance_sheet"))
      }
      if (is.finite(sh$shares) && sh$shares > 0) {
        return(list(shares = sh$shares, method = sh$method %||% "none"))
      }
      list(shares = NA_real_, method = "none")
    }

    # Keep Industry Average ROE aligned with Dashboard industry (still editable)
    observeEvent(industry_choice(), {
      updateNumericInput(session, "roe_industry", value = industry_roe_pct())
    }, ignoreNULL = TRUE, ignoreInit = FALSE)

    observeEvent(input$roe_method, {
      if (!identical(input$roe_method, "industry")) return()
      updateNumericInput(session, "roe_industry", value = industry_roe_pct())
    }, ignoreInit = TRUE)

    # ----- Sync B0 / ROE / payout from statements -----
    observeEvent(list(d_balance_sheet(), d_income_statement(), d_cash_flow(),
                      current_price(), quote_price(), market_cap(), current_ticker()), {
      req(d_balance_sheet(), d_income_statement())
      df_bs <- d_balance_sheet()

      sh_ri <- .ri_resolve_shares(df_bs)
      shares <- sh_ri$shares
      equity <- common_stock_equity(df_bs)
      q_ccy <- tryCatch(quote_currency(), error = function(e) NA_character_)
      f_ccy <- tryCatch(financial_currency(), error = function(e) NA_character_)

      if (!is.na(equity) && is.finite(shares) && shares > 0) {
        # Scaled BS is already in session/quote units when money_scaled; else convert.
        eq_ccy <- equity_money_ccy(df_bs, session_ccy = q_ccy, statement_ccy = f_ccy)
        b0 <- per_share_in_quote(
          equity, shares,
          equity_ccy = eq_ccy,
          to_ccy = q_ccy,
          share_method = sh_ri$method,
          statement_ccy = f_ccy
        )
        updateNumericInput(session, "b0", value = if (is.finite(b0)) round(b0, 2) else NA_real_)
      } else updateNumericInput(session, "b0", value = NA_real_)

      ni <- common_net_income(d_income_statement())
      if (!is.na(ni) && !is.na(equity) && equity > 0) {
        roe <- (ni / equity) * 100
        updateNumericInput(session, "ri_roe", value = round(.ri_clip(roe, -50, 80), 2))
      } else updateNumericInput(session, "ri_roe", value = NA_real_)

      cf <- tryCatch(d_cash_flow(), error = function(e) NULL)
      # See ri_cash_dividends_for_payout(): Yahoo CF without Preferred must not wipe payout to NA.
      div_paid_total <- if (exists("ri_cash_dividends_for_payout", mode = "function")) {
        ri_cash_dividends_for_payout(cf)
      } else if (!is.null(cf) && is.data.frame(cf) && nrow(cf) > 0L) {
        abs(common_cash_dividends(cf))
      } else {
        NA_real_
      }
      if (is.finite(div_paid_total) && is.finite(ni) && ni > 0) {
        payout <- .ri_clip((div_paid_total / ni) * 100, 0, 100)
        updateNumericInput(session, "ri_payout", value = round(payout, 2))
      } else {
        updateNumericInput(session, "ri_payout", value = NA_real_)
      }

      if (!is.null(global_g) && !is.null(global_g()) && is.finite(global_g())) {
        updateNumericInput(session, "ri_g", value = round(as.numeric(global_g()), 2))
      }
    })

    output$ui_ri_param_sources <- renderUI({
      tags$ul(
        style = "margin: 4px 0 0 0; padding-left: 18px; color: #555; font-size: 12px;",
        tags$li(tags$b("B0: "), ui_str("ri_src_b0", .loc())),
        tags$li(tags$b("ROE: "), ui_str("ri_src_roe", .loc())),
        tags$li(tags$b("Payout: "), ui_str("ri_src_payout", .loc())),
        tags$li(tags$b("Ke: "), ui_str("ri_src_ke", .loc())),
        tags$li(tags$b("g: "), ui_str("ri_src_g", .loc()))
      )
    })

    output$ui_ri_source_notes <- renderUI({
      b0 <- suppressWarnings(as.numeric(input$b0)[1])
      ke <- suppressWarnings(as.numeric(input$ri_ke)[1])
      g <- suppressWarnings(as.numeric(input$ri_g)[1])
      roe <- suppressWarnings(as.numeric(input$ri_roe)[1])
      payout <- suppressWarnings(as.numeric(input$ri_payout)[1])
      tags$div(
        style = "margin: 0 0 10px 0; padding: 8px 10px; background: #f8f9fa; border-radius: 6px; font-size: 12px; color: #444;",
        tags$b(ui_str("ri_source_applied", .loc())),
        tags$ul(
          style = "margin: 4px 0 0 0; padding-left: 18px;",
          tags$li(sprintf(ui_str("ri_source_b0", .loc()),
                          if (is.finite(b0)) sprintf("%.2f", b0) else "N/A")),
          tags$li(sprintf(ui_str("ri_source_ke", .loc()),
                          if (is.finite(ke)) sprintf("%.2f", ke) else "N/A")),
          tags$li(sprintf(ui_str("ri_source_g", .loc()),
                          if (is.finite(g)) sprintf("%.2f", g) else "N/A")),
          tags$li(sprintf(ui_str("ri_source_roe", .loc()),
                          if (is.finite(roe)) sprintf("%.2f", roe) else "N/A")),
          tags$li(sprintf(ui_str("ri_source_payout", .loc()),
                          if (is.finite(payout)) sprintf("%.2f", payout) else "N/A"))
        )
      )
    })

    observeEvent(input$btn_sync_b0, {
      req(d_balance_sheet())
      df_bs <- d_balance_sheet()
      sh_ri <- .ri_resolve_shares(df_bs)
      shares <- sh_ri$shares
      equity <- common_stock_equity(df_bs)
      q_ccy <- tryCatch(quote_currency(), error = function(e) NA_character_)
      f_ccy <- tryCatch(financial_currency(), error = function(e) NA_character_)
      if (!is.na(equity) && is.finite(shares) && shares > 0) {
        eq_ccy <- equity_money_ccy(df_bs, session_ccy = q_ccy, statement_ccy = f_ccy)
        calc_b0 <- per_share_in_quote(
          equity, shares,
          equity_ccy = eq_ccy,
          to_ccy = q_ccy,
          share_method = sh_ri$method,
          statement_ccy = f_ccy
        )
        if (is.finite(calc_b0)) {
          updateNumericInput(session, "b0", value = round(calc_b0, 2))
          showNotification(gsub("{val}", paste0(money_prefix(quote_currency()), round(calc_b0, 2)), ui_str("ri_b0_updated", .loc()), fixed = TRUE), type = "message")
        } else {
          showNotification(ui_str("ri_b0_fx_fail", .loc()), type = "error")
        }
      } else {
        showNotification(ui_str("ri_b0_fields_fail", .loc()), type = "error")
      }
    })

    observeEvent(input$btn_reset_ri_params, {
      updateNumericInput(session, "ri_years", value = APP_DEFAULTS$ri_years %||% 5)
      g_reset <- if (!is.null(global_g) && !is.null(global_g()) && is.finite(global_g())) {
        round(as.numeric(global_g()), 2)
      } else {
        APP_DEFAULTS$sgr %||% 2.0
      }
      updateNumericInput(session, "ri_g", value = g_reset)
      if (!is.null(global_re()) && is.finite(global_re())) {
        updateNumericInput(session, "ri_ke", value = round(global_re() * 100, 2))
      } else if (is.finite(APP_DEFAULTS$ddm_ke)) {
        updateNumericInput(session, "ri_ke", value = APP_DEFAULTS$ddm_ke)
      }
      updateNumericInput(session, "ri_roe", value = APP_DEFAULTS$ri_roe %||% 15)
      updateNumericInput(session, "ri_payout", value = APP_DEFAULTS$ri_payout %||% 40)
      updateSelectInput(session, "roe_method", selected = APP_DEFAULTS$roe_method %||% "constant")
      updateNumericInput(session, "roe_industry", value = industry_roe_pct())
      # Re-sync B0 from statements when available
      tryCatch({
        df_bs <- d_balance_sheet()
        if (!is.null(df_bs) && is.data.frame(df_bs) && nrow(df_bs) > 0) {
          sh_ri <- .ri_resolve_shares(df_bs)
          equity <- common_stock_equity(df_bs)
          q_ccy <- tryCatch(quote_currency(), error = function(e) NA_character_)
          f_ccy <- tryCatch(financial_currency(), error = function(e) NA_character_)
          if (!is.na(equity) && is.finite(sh_ri$shares) && sh_ri$shares > 0) {
            eq_ccy <- equity_money_ccy(df_bs, session_ccy = q_ccy, statement_ccy = f_ccy)
            b0 <- per_share_in_quote(
              equity, sh_ri$shares,
              equity_ccy = eq_ccy, to_ccy = q_ccy,
              share_method = sh_ri$method, statement_ccy = f_ccy
            )
            if (is.finite(b0)) updateNumericInput(session, "b0", value = round(b0, 2))
          }
        }
      }, error = function(e) invisible(NULL))
      showNotification(ui_str("ri_reset", .loc()), type = "message")
    })

    observeEvent(global_re(), {
      req(global_re())
      follow <- tryCatch(ri_use_estimated_ke(), error = function(e) TRUE)
      if (!isTRUE(follow)) return()
      updateNumericInput(session, "ri_ke", value = round(global_re() * 100, 2))
    })

    observeEvent(global_g(), {
      req(!is.null(global_g()), is.finite(global_g()))
      g_val <- round(as.numeric(global_g()), 2)
      if (is.null(input$ri_g) || abs(as.numeric(input$ri_g) - g_val) > 1e-4) {
        updateNumericInput(session, "ri_g", value = g_val)
      }
    }, ignoreInit = FALSE)

    # Keep custom ROE vector length aligned with forecast years
    observeEvent(list(input$ri_years, input$roe_method), {
      req(identical(input$roe_method, "custom"))
      n <- max(1L, as.integer(input$ri_years %||% 5))
      cur <- .parse_roe_pct_vector(input$roe_custom_txt)
      start <- (input$ri_roe %||% 15) / 100
      if (length(cur) < 1L) cur <- start
      if (length(cur) < n) cur <- c(cur, rep(utils::tail(cur, 1), n - length(cur)))
      if (length(cur) > n) cur <- cur[seq_len(n)]
      updateTextInput(session, "roe_custom_txt", value = paste(round(cur * 100, 1), collapse = ", "))
    }, ignoreInit = TRUE)

    output$ui_roe_method_params <- renderUI({
      method <- input$roe_method %||% "constant"
      if (identical(method, "industry")) {
        helpText(gsub("{pct}", sprintf("%.1f", industry_roe_pct()), ui_str("ri_ind_roe_help", .loc()), fixed = TRUE))
      } else if (identical(method, "constant")) {
        helpText(ui_str("ri_const_roe_help", .loc()))
      } else {
        NULL
      }
    })

    roe_path_pct <- reactive({
      n <- max(1L, as.integer(input$ri_years %||% 5))
      method <- input$roe_method %||% "constant"
      start <- (input$ri_roe %||% 15) / 100
      term <- (input$roe_terminal %||% (input$ri_roe %||% 15)) / 100
      ind <- (input$roe_industry %||% 12) / 100
      custom <- if (identical(method, "custom")) {
        .parse_roe_pct_vector(input$roe_custom_txt)
      } else {
        NULL
      }
      build_roe_path(method, n, start, term, ind, custom) * 100
    })

    output$ui_roe_path_preview <- renderUI({
      path <- tryCatch(roe_path_pct(), error = function(e) numeric(0))
      if (!length(path)) return(NULL)
      tags$div(
        style = "margin-top: 8px; font-size: 13px; color: #34495e;",
        tags$b(paste0(ui_str("ri_roe_path", .loc()), " ")),
        paste(sprintf("%.1f", path), collapse = " → ")
      )
    })

    .ri_calc_requested <- function() {
      btn <- suppressWarnings(as.integer(input$btn_calc_ri)[1])
      pulse <- suppressWarnings(as.integer(auto_calc_pulse())[1])
      (is.finite(btn) && btn >= 1L) || (is.finite(pulse) && pulse >= 1L)
    }

    # ----- Core valuation（需「試算 RI」或自動試算 pulse）-----
    ri_calc <- eventReactive(list(input$btn_calc_ri, auto_calc_pulse()), {
      if (!isTRUE(integrity_ready())) return(list(status = "idle"))
      if (!isTRUE(.ri_calc_requested())) {
        return(list(status = "idle"))
      }
      req(!is.null(input$b0), !is.null(input$ri_ke), !is.null(input$ri_g),
          !is.null(input$ri_years), !is.null(input$ri_payout), !is.null(input$ri_roe))

      n <- max(1L, as.integer(input$ri_years))
      method <- input$roe_method %||% "constant"
      path_dec <- build_roe_path(
        method = method,
        n = n,
        roe_start = (input$ri_roe %||% 15) / 100,
        roe_terminal = (input$roe_terminal %||% (input$ri_roe %||% 15)) / 100,
        roe_industry = (input$roe_industry %||% 12) / 100,
        custom_vec = if (identical(method, "custom")) .parse_roe_pct_vector(input$roe_custom_txt) else NULL
      )

      compute_ri_valuation(
        b0 = input$b0,
        ke = (input$ri_ke %||% 8) / 100,
        g = (input$ri_g %||% 2) / 100,
        n = n,
        payout = (input$ri_payout %||% 0) / 100,
        roe_path = path_dec,
        validate = TRUE, locale = .loc()
      )
    }, ignoreNULL = FALSE)

    # ----- Warnings -----
    output$ui_ri_warnings <- renderUI({
      res <- tryCatch(ri_calc(), error = function(e) list(status = "idle"))
      if (identical(res$status, "idle") || is.null(res$status)) {
        return(div(
          style = "margin-bottom:10px;padding:12px;background:#eef5ff;border-left:5px solid #3498db;border-radius:4px;color:#2c3e50;",
          icon("info-circle"), " ",
          ui_str("ri_idle_hint", .loc())
        ))
      }
      tags_list <- list()

      if (!is.null(res$message) && identical(res$status, "error")) {
        tags_list <- c(tags_list, list(
          div(
            style = "margin-bottom:10px;padding:12px;background:#fdf2f2;border-left:5px solid #d9534f;border-radius:4px;color:#a94442;font-weight:600;",
            icon("exclamation-triangle"), " ", res$message
          )
        ))
      }

      for (w in res$warnings %||% character(0)) {
        tags_list <- c(tags_list, list(
          div(
            style = "margin-bottom:8px;padding:10px;background:#fff8e6;border-left:5px solid #f0ad4e;border-radius:4px;color:#8a6d3b;",
            icon("exclamation-circle"), " ", w
          )
        ))
      }

      if (identical(res$status, "success") && is.finite(res$tv_ratio)) {
        if (res$tv_ratio > 0.85) {
          tags_list <- c(tags_list, list(
            div(
              style = "margin-bottom:10px;padding:12px;background:#fdf2f2;border-left:5px solid #d9534f;border-radius:4px;color:#a94442;font-weight:600;",
              icon("fire"), " ",
              ui_str("ri_tv_high", .loc())
            )
          ))
        } else if (res$tv_ratio > 0.70) {
          tags_list <- c(tags_list, list(
            div(
              style = "margin-bottom:10px;padding:12px;background:#fff8e6;border-left:5px solid #f0ad4e;border-radius:4px;color:#8a6d3b;font-weight:600;",
              icon("exclamation-triangle"), " ",
              ui_str("ri_tv_sens", .loc())
            )
          ))
        }
      }

      if (!length(tags_list)) return(NULL)
      do.call(tagList, tags_list)
    })

    # ----- Overview KPI valueBoxes -----
    output$vbx_ri_fv <- renderValueBox({
      res <- ri_calc()
      raw <- if (!identical(res$status, "success") || !is.finite(res$intrinsic)) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), sprintf("%.2f", res$intrinsic))
      }
      valueBox(
        ynow_model_result_num(raw),
        ui_str("ri_vbx_fv", .loc()),
        icon = icon("gem"), color = "purple"
      )
    })
    output$vbx_ri_b0 <- renderValueBox({
      res <- ri_calc()
      val <- if (!identical(res$status, "success") || !is.finite(res$b0)) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), sprintf("%.2f", res$b0))
      }
      valueBox(val, ui_str("ri_vbx_b0", .loc()), icon = icon("book"), color = "aqua")
    })
    output$vbx_ri_pv <- renderValueBox({
      res <- ri_calc()
      val <- if (!identical(res$status, "success") || !is.finite(res$pv_ri)) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), sprintf("%.2f", res$pv_ri))
      }
      valueBox(val, ui_str("ri_vbx_pv", .loc()), icon = icon("chart-line"), color = "green")
    })
    output$vbx_ri_tv <- renderValueBox({
      res <- ri_calc()
      val <- if (!identical(res$status, "success") || !is.finite(res$pv_terminal)) {
        "N/A"
      } else {
        paste0(money_prefix(quote_currency()), sprintf("%.2f", res$pv_terminal))
      }
      valueBox(val, ui_str("ri_vbx_tv", .loc()), icon = icon("flag"), color = "maroon")
    })

    # ----- Breakdown cards -----
    output$ui_ri_breakdown <- renderUI({
      res <- ri_calc()
      if (!identical(res$status, "success")) return(NULL)

      card <- function(label, value, sub = NULL, accent = "#2c3e50", bg = "#fcfcfc") {
        div(
          style = paste0(
            "flex:1;min-width:140px;margin:6px;padding:14px 12px;text-align:center;",
            "background:", bg, ";border:1px solid #e5e5e5;border-radius:8px;"
          ),
          p(style = "font-size:12px;color:#7f8c8d;margin:0 0 6px 0;font-weight:700;text-transform:uppercase;", label),
          p(style = paste0("font-size:22px;font-weight:700;margin:0;color:", accent, ";"), value),
          if (!is.null(sub)) p(style = "font-size:11px;color:#95a5a6;margin:6px 0 0 0;", sub)
        )
      }

      tv_pct <- if (is.finite(res$tv_ratio)) sprintf("%.1f%%", 100 * res$tv_ratio) else "N/A"
      tv_col <- if (is.finite(res$tv_ratio) && res$tv_ratio > 0.85) "#d9534f"
      else if (is.finite(res$tv_ratio) && res$tv_ratio > 0.70) "#e67e22"
      else "#8e44ad"

      tagList(
        h4(tags$b(ui_str("ri_breakdown_title", .loc())), style = "margin: 8px 0 4px 0;"),
        div(
          style = "display:flex;flex-wrap:wrap;justify-content:space-between;align-items:stretch;",
          card(ui_str("ri_card_b0", .loc()), paste0(money_prefix(quote_currency()), sprintf("%.2f", res$b0))),
          card(ui_str("ri_card_pv_ri", .loc()), paste0(money_prefix(quote_currency()), sprintf("%.2f", res$pv_ri)),
               accent = if (res$pv_ri >= 0) "#27ae60" else "#c0392b"),
          card(ui_str("ri_card_pv_tv", .loc()), paste0(money_prefix(quote_currency()), sprintf("%.2f", res$pv_terminal)),
               accent = "#8e44ad"),
          card(ui_str("ri_card_iv", .loc()), paste0(money_prefix(quote_currency()), sprintf("%.2f", res$intrinsic)),
               accent = "#1abc9c", bg = "#e8f8f5"),
          card(ui_str("ri_card_tv_share", .loc()), tv_pct, accent = tv_col,
               sub = "PV_Terminal / Intrinsic")
        ),
        p(
          style = "font-size:12px;color:#7f8c8d;margin-top:4px;",
          ui_str("ri_iv_identity", .loc())
        )
      )
    })

    # ----- Waterfall -----
    output$plt_ri_waterfall <- renderPlotly({
      res <- ri_calc()
      validate(need(identical(res$status, "success"), ui_str("ri_waterfall_need", .loc())))

      # Plotly waterfall: measure relative/total
      x <- c(ui_str("ri_wf_b0", .loc()), ui_str("ri_wf_ri", .loc()), ui_str("ri_wf_tv", .loc()), ui_str("ri_wf_iv", .loc()))
      measure <- c("absolute", "relative", "relative", "total")
      y <- c(res$b0, res$pv_ri, res$pv_terminal, res$intrinsic)
      text <- sprintf("$%.2f", y)

      plot_ly(
        type = "waterfall",
        x = x,
        measure = measure,
        y = y,
        text = text,
        textposition = "outside",
        connector = list(line = list(color = "#95a5a6")),
        increasing = list(marker = list(color = "#27ae60")),
        decreasing = list(marker = list(color = "#c0392b")),
        totals = list(marker = list(color = "#1abc9c"))
      ) %>%
        layout(
          title = list(text = ui_str("ri_wf_title", .loc()), font = list(size = 14)),
          yaxis = list(title = gsub("{ccy}", money_label(), ui_str("ri_wf_y", .loc()), fixed = TRUE), zeroline = TRUE),
          xaxis = list(title = ""),
          margin = list(t = 50, b = 80)
        )
    })

    # ----- Trajectory (ggplot) -----
    output$plt_ri_trajectory <- renderPlot({
      res <- ri_calc()
      req(identical(res$status, "success"))
      df <- res$df
      df$Cum_PV_RI <- cumsum(df$PV_RI)
      df$Intrinsic_Path <- res$b0 + df$Cum_PV_RI

      ggplot(df, aes(x = as.factor(Year))) +
        geom_bar(aes(y = Intrinsic_Path, fill = ui_str("ri_traj_fill", .loc())),
                 stat = "identity", alpha = 0.7) +
        geom_hline(yintercept = res$b0, linetype = "dashed", color = "#34495e", linewidth = 1.1) +
        geom_hline(yintercept = res$intrinsic, linetype = "dotted", color = "#1abc9c", linewidth = 1) +
        geom_point(aes(y = Intrinsic_Path), size = 3, color = "#2980b9") +
        geom_line(aes(y = Intrinsic_Path, group = 1), color = "#2980b9", linewidth = 1) +
        scale_fill_manual(name = "", values = stats::setNames("#aed6f1", ui_str("ri_traj_fill", .loc()))) +
        scale_y_continuous(labels = label_chart_number(prefix = money_prefix(quote_currency()))) +
        theme_minimal(base_size = 13) +
        labs(
          x = ui_str("ri_traj_x", .loc()),
          y = gsub("{ccy}", money_label(), ui_str("ri_traj_y", .loc()), fixed = TRUE),
          caption = gsub("{px}", paste0(money_prefix(quote_currency()), sprintf("%.2f", res$intrinsic)), ui_str("ri_traj_caption", .loc()), fixed = TRUE)
        ) +
        theme(legend.position = "bottom")
    })

    # ----- Forecast detail DT -----
    output$tbl_ri_details <- DT::renderDataTable({
      res <- ri_calc()
      validate(need(identical(res$status, "success"), ui_str("ri_need_table", .loc())))
      df <- res$df
      out <- data.frame(
        Year = df$Year,
        `Beginning BV` = round(df$Beg_BV, 4),
        `ROE (%)` = round(df$ROE * 100, 2),
        `Net Income` = round(df$Net_Income, 4),
        Dividend = round(df$Dividend, 4),
        `Ending BV` = round(df$End_BV, 4),
        `Residual Income` = round(df$RI, 4),
        `PV(RI)` = round(df$PV_RI, 4),
        check.names = FALSE
      )
      DT::datatable(
        out,
        rownames = FALSE,
        options = list(dom = "t", pageLength = 20, scrollX = TRUE),
        class = "stripe hover compact"
      ) %>%
        DT::formatCurrency(
          columns = c("Beginning BV", "Net Income", "Dividend", "Ending BV",
                      "Residual Income", "PV(RI)"),
          currency = dt_currency_symbol(), digits = 2
        )
    })

    # ----- Sensitivity matrix -----
    .ri_sens_grid <- reactive({
      res0 <- ri_calc()
      validate(need(identical(res0$status, "success") || !is.null(input$b0), ui_str("ri_need_b0", .loc())))

      g_grid <- c(0.02, 0.03, 0.04, 0.05, 0.06)
      ke_grid <- c(0.08, 0.09, 0.10, 0.11, 0.12)
      n <- max(1L, as.integer(input$ri_years %||% 5))
      method <- input$roe_method %||% "constant"
      path_dec <- build_roe_path(
        method = method,
        n = n,
        roe_start = (input$ri_roe %||% 15) / 100,
        roe_terminal = (input$roe_terminal %||% (input$ri_roe %||% 15)) / 100,
        roe_industry = (input$roe_industry %||% 12) / 100,
        custom_vec = if (identical(method, "custom")) .parse_roe_pct_vector(input$roe_custom_txt) else NULL
      )
      b0 <- input$b0 %||% NA_real_
      payout <- (input$ri_payout %||% 0) / 100

      mat_v <- matrix(NA_real_, nrow = length(g_grid), ncol = length(ke_grid),
                      dimnames = list(
                        paste0("g=", g_grid * 100, "%"),
                        paste0("Ke=", ke_grid * 100, "%")
                      ))
      mat_tv <- mat_v
      for (i in seq_along(g_grid)) {
        for (j in seq_along(ke_grid)) {
          cell <- compute_ri_valuation(
            b0 = b0, ke = ke_grid[j], g = g_grid[i], n = n,
            payout = payout, roe_path = path_dec, validate = FALSE
          )
          if (identical(cell$status, "success")) {
            mat_v[i, j] <- cell$intrinsic
            mat_tv[i, j] <- cell$tv_ratio
          }
        }
      }
      list(
        value = mat_v, tv = mat_tv,
        g_grid = g_grid, ke_grid = ke_grid,
        cur_g = (input$ri_g %||% 2) / 100,
        cur_ke = (input$ri_ke %||% 8) / 100
      )
    })

    output$tbl_ri_sensitivity <- DT::renderDataTable({
      grid <- .ri_sens_grid()
      mat <- round(grid$value, 2)
      df <- as.data.frame(mat, check.names = FALSE)
      df <- cbind(`g \\ Ke` = rownames(mat), df)
      rownames(df) <- NULL

      # Highlight current Ke/g cell via JS after draw
      cur_g_i <- which.min(abs(grid$g_grid - grid$cur_g))
      cur_ke_j <- which.min(abs(grid$ke_grid - grid$cur_ke))
      # DT is 0-indexed; +1 for rowname col
      target_row <- cur_g_i - 1L
      target_col <- cur_ke_j  # +1 offset handled in JS below (column 0 = label)

      brks <- suppressWarnings(pretty(range(mat, na.rm = TRUE), n = 8))
      if (!length(brks) || any(!is.finite(brks))) {
        brks <- c(0, 1)
      }
      clrs <- grDevices::colorRampPalette(c("#f5b7b1", "#fef9e7", "#abebc6"))(length(brks) + 1)

      DT::datatable(
        df,
        rownames = FALSE,
        selection = "none",
        options = list(
          dom = "t",
          ordering = FALSE,
          pageLength = 10,
          columnDefs = list(list(className = "dt-center", targets = "_all")),
          rowCallback = htmlwidgets::JS(sprintf(
            "function(row, data, displayNum, displayIndex) {
               if (displayIndex === %d) {
                 $('td', row).eq(%d).css({
                   'outline': '3px solid #2980b9',
                   'outline-offset': '-3px',
                   'font-weight': '700'
                 });
               }
             }",
            target_row, cur_ke_j
          ))
        )
      ) %>%
        DT::formatStyle(
          columns = names(df)[-1],
          backgroundColor = DT::styleInterval(brks, clrs)
        ) %>%
        DT::formatCurrency(columns = names(df)[-1], currency = dt_currency_symbol(), digits = 2)
    })

    output$plt_ri_heatmap <- renderPlotly({
      loc <- .loc()
      grid <- .ri_sens_grid()
      validate(need(
        any(is.finite(grid$value)),
        ui_str("sens_heatmap_ri_empty", loc)
      ))

      # Shared helper expects rows = discount (Ke), cols = terminal g.
      # .ri_sens_grid stores value as rows = g, cols = Ke → transpose.
      z <- t(grid$value)
      tv <- t(grid$tv)
      disc_vals <- grid$ke_grid * 100
      g_vals <- grid$g_grid * 100
      hover_extra <- matrix("", nrow = nrow(z), ncol = ncol(z))
      for (i in seq_len(nrow(z))) {
        for (j in seq_len(ncol(z))) {
          if (is.finite(tv[i, j])) {
            hover_extra[i, j] <- sprintf("TV ratio: %.1f%%", 100 * tv[i, j])
          }
        }
      }
      cur_ke_i <- which.min(abs(grid$ke_grid - grid$cur_ke))
      cur_g_j <- which.min(abs(grid$g_grid - grid$cur_g))

      ynow_sensitivity_heatmap(
        z = z,
        disc_vals = disc_vals,
        g_vals = g_vals,
        disc_label = "Ke",
        title = ui_str("sens_heatmap_title_ri", loc),
        colorbar_title = ui_str("sens_heatmap_colorbar", loc),
        x_title = ui_str("sens_heatmap_x_g", loc),
        y_title = ui_str("sens_heatmap_y_ke", loc),
        na_label = ui_str("sens_heatmap_na", loc),
        hover_extra = hover_extra,
        center_ij = c(cur_ke_i, cur_g_j)
      )
    })

    # 頁底：單位 B0 公式參數相對 ±1% 邊際彈性（與 DCF 相同 |ε| 定義）
    output$param_sensitivity_table <- renderTable({
      shock_pct <- if (exists("PARAM_SENSITIVITY_SHOCK", inherits = TRUE)) PARAM_SENSITIVITY_SHOCK else 0.01
      b0 <- suppressWarnings(as.numeric(input$b0)[1])
      ke0 <- suppressWarnings(as.numeric(input$ri_ke)[1])
      g0 <- suppressWarnings(as.numeric(input$ri_g)[1])
      n0 <- suppressWarnings(as.numeric(input$ri_years)[1])
      pay0 <- suppressWarnings(as.numeric(input$ri_payout)[1])
      roe0 <- suppressWarnings(as.numeric(input$ri_roe)[1])
      term0 <- suppressWarnings(as.numeric(input$roe_terminal)[1])
      ind0 <- suppressWarnings(as.numeric(input$roe_industry)[1])
      n0_i <- max(1L, as.integer(round(if (is.finite(n0)) n0 else 5)))
      method <- input$roe_method %||% "constant"
      custom_vec <- if (identical(method, "custom")) .parse_roe_pct_vector(input$roe_custom_txt) else NULL

      .path <- function(n = n0_i, roe_pct = roe0, term_pct = term0, ind_pct = ind0) {
        build_roe_path(
          method = method,
          n = n,
          roe_start = (if (is.finite(roe_pct)) roe_pct else 15) / 100,
          roe_terminal = (if (is.finite(term_pct)) term_pct else if (is.finite(roe_pct)) roe_pct else 15) / 100,
          roe_industry = (if (is.finite(ind_pct)) ind_pct else 12) / 100,
          custom_vec = custom_vec
        )
      }
      .v <- function(b0u = 1, ke_pct = ke0, g_pct = g0, n = n0_i,
                     payout_pct = pay0, path = NULL) {
        if (is.null(path)) path <- .path(n = n)
        .ri_formula_v(
          b0 = b0u,
          ke = ke_pct / 100,
          g = g_pct / 100,
          n = n,
          payout = (if (is.finite(payout_pct)) payout_pct else 0) / 100,
          roe_path = path
        )
      }
      v0 <- .v()
      loc <- .loc()
      ps <- function(key) ui_str(key, loc)
      validate(need(
        is.finite(v0),
        ps("ri_sens_need")
      ))
      .rel <- function(x, sign = -1) .param_rel_shock(x, sign = sign, shock = shock_pct)
      b0_show <- if (is.finite(b0)) b0 else 1
      b0_unit <- if (is.finite(b0)) money_prefix(quote_currency()) else "x"
      n_dn <- if (n0_i > 1L) n0_i - 1L else n0_i
      n_up <- n0_i + 1L

      rows <- list(
        .param_sensitivity_infl_row(
          ps("ri_sens_b0"), b0_show, b0_unit, v0,
          .v(b0u = 1 - shock_pct), .v(b0u = 1 + shock_pct),
          ps("ri_sens_note_b0"),
          locale = loc
        )
      )
      if (.param_sensitivity_rel_ok(ke0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_ke"), ke0, "%", v0,
          .v(ke_pct = .rel(ke0, -1)), .v(ke_pct = .rel(ke0, +1)),
          ps("ri_sens_note_ke"),
          locale = loc
        )
      }
      if (.param_sensitivity_rel_ok(g0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_g"), g0, "%", v0,
          .v(g_pct = .rel(g0, -1)), .v(g_pct = .rel(g0, +1)),
          ps("ri_sens_note_g"),
          locale = loc
        )
      }
      if (!identical(method, "custom") && .param_sensitivity_rel_ok(roe0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_roe"), roe0, "%", v0,
          .v(path = .path(roe_pct = .rel(roe0, -1))),
          .v(path = .path(roe_pct = .rel(roe0, +1))),
          ps("ri_sens_note_roe"),
          locale = loc
        )
      }
      if (identical(method, "linear") && .param_sensitivity_rel_ok(term0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_roe_term"), term0, "%", v0,
          .v(path = .path(term_pct = .rel(term0, -1))),
          .v(path = .path(term_pct = .rel(term0, +1))),
          ps("ri_sens_note_roe_term"),
          locale = loc
        )
      }
      if (identical(method, "industry") && .param_sensitivity_rel_ok(ind0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_roe_ind"), ind0, "%", v0,
          .v(path = .path(ind_pct = .rel(ind0, -1))),
          .v(path = .path(ind_pct = .rel(ind0, +1))),
          ps("ri_sens_note_roe_ind"),
          locale = loc
        )
      }
      if (.param_sensitivity_rel_ok(pay0)) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_payout"), pay0, "%", v0,
          .v(payout_pct = .rel(pay0, -1)), .v(payout_pct = .rel(pay0, +1)),
          ps("ri_sens_note_payout"),
          locale = loc
        )
      }
      if (identical(method, "custom") && length(custom_vec) >= 1L &&
          any(vapply(custom_vec, .param_sensitivity_rel_ok, logical(1)))) {
        rows[[length(rows) + 1]] <- .param_sensitivity_infl_row(
          ps("ri_sens_roe_custom"), ps("ri_sens_custom_all"), "", v0,
          .v(path = custom_vec * (1 - shock_pct)),
          .v(path = custom_vec * (1 + shock_pct)),
          ps("ri_sens_note_custom"),
          locale = loc
        )
      }
      if (isTRUE(use_estimated_re())) {
        rf0 <- suppressWarnings(as.numeric(capm_rf())[1])
        beta0 <- suppressWarnings(as.numeric(capm_beta())[1])
        rm0 <- suppressWarnings(as.numeric(capm_rm())[1])
        capm_rows <- .param_sensitivity_capm_ke_rows(
          v0, function(ke_pct) .v(ke_pct = ke_pct),
          rf0, beta0, rm0, shock = shock_pct, locale = loc
        )
        if (length(capm_rows)) rows <- c(rows, capm_rows)
      }
      rows[[length(rows) + 1]] <- .param_sensitivity_infl_row_xy(
        ps("ri_sens_n"), n0_i, "n", v0,
        .v(n = n_dn), .v(n = n_up),
        n0_i, n_dn, n_up,
        ps("ri_sens_note_n"),
        locale = loc
      )
      .param_sensitivity_sort_by_abs_eps(do.call(rbind, rows))
    }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")

    # Core explainability: Why this RI Fair Value (not appendix)
    output$value_why <- renderUI({
      loc <- .loc()
      empty_msg <- tryCatch(
        ui_str("explain_ri_why_empty", loc),
        error = function(e) "Run Search / Calculate RI to see B0, ROE, Ke, and RI path."
      )
      if (!exists("ynow_value_why_panel", mode = "function") ||
          !exists("ynow_ri_why_rows", mode = "function")) {
        return(tags$p(style = "color:#888;", empty_msg))
      }
      res <- tryCatch(ri_calc(), error = function(e) NULL)
      ok <- !is.null(res) && identical(res$status, "success")
      rows <- if (isTRUE(ok)) {
        roe0 <- tryCatch({
          if (!is.null(res$df) && is.data.frame(res$df) && "ROE" %in% names(res$df)) {
            suppressWarnings(as.numeric(res$df$ROE[[1]])[1]) * 100
          } else {
            NA_real_
          }
        }, error = function(e) NA_real_)
        ynow_ri_why_rows(
          b0 = res$b0,
          ke_pct = suppressWarnings(as.numeric(res$ke)[1]) * 100,
          roe_pct = roe0,
          g_pct = suppressWarnings(as.numeric(res$g)[1]) * 100,
          pv_ri = res$pv_ri,
          tv = res$pv_terminal,
          price = res$intrinsic,
          locale = loc
        )
      } else {
        NULL
      }
      ynow_value_why_panel(
        title = tryCatch(ui_str("explain_ri_why_title", loc), error = function(e) "Why this Fair Value (RI)"),
        rows = rows,
        empty_message = empty_msg,
        footnote = tryCatch(ui_str("explain_ri_why_foot", loc), error = function(e) NULL)
      )
    })

    # Preserve external contract
    return(list(
      source_ready = .echo_guard$ready,
      ri_price = reactive({
        res <- ri_calc()
        if (identical(res$status, "success")) res$intrinsic else NA_real_
      }),
      ri_result = ri_calc
    ))
  })
}
