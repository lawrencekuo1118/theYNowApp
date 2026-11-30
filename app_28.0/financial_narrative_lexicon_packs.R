# ==========================================
# FNI 詞庫／關聯庫 packages (versioned data)
# ==========================================
# Gazetteer, industry_noun packs, association priors, matrix calibration.
# Engineering heuristics — not academic standards, not ticker-specific
# valuation formulas. The association matrix that consumes these priors
# stays engine-internal (no UI table).
# Design: docs/financial-narrative-traditional.md §4.

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

.ynow_fni_pack_ent <- function(canonical, market, aliases,
                               default_role = "",
                               industries = character(0)) {
  al <- unique(c(canonical, as.character(aliases)))
  al <- al[nzchar(al)]
  list(
    entity_id = paste(market, canonical, sep = ":"),
    canonical = canonical,
    market = market,
    aliases = al,
    default_role = as.character(default_role %||% "")[1],
    industries = as.character(industries)
  )
}

.ynow_fni_pack_edge <- function(trigger_category, entity_id, preferred_role, weight) {
  list(
    trigger_category = trigger_category,
    entity_id = entity_id,
    preferred_role = preferred_role,
    weight = as.numeric(weight)[1]
  )
}

.ynow_fni_pack_terms <- function(terms) {
  lapply(terms, function(t) {
    term <- as.character(t)[1]
    lang <- if (grepl("[A-Za-z]", term)) "en" else "zh-TW"
    list(term = term, lang = lang, aliases = term)
  })
}

#' TW + US 法人／company gazetteer (aliases, market, optional default_role).
#' default_role is a prior only — never a forced fill when cues conflict.
ynow_fni_lexicon_entity_gazetteer <- function() {
  e <- .ynow_fni_pack_ent
  c(
    # --- Taiwan: semiconductors / electronics ---
    list(e("台積電", "tw", c("台積電", "台積", "TSMC", "Taiwan Semiconductor Manufacturing", "Taiwan Semiconductor"), industries = "sc.Foundry")),
    list(e("聯發科", "tw", c("聯發科", "MediaTek"), industries = "sc.IC_Design")),
    list(e("聯電", "tw", c("聯電", "聯華電子", "UMC", "United Microelectronics"), industries = "sc.Foundry")),
    list(e("日月光", "tw", c("日月光", "日月光投控", "ASE Technology", "ASE"), industries = "sc.Packaging")),
    list(e("力積電", "tw", c("力積電", "PSMC"), industries = "sc.Foundry")),
    list(e("世界先進", "tw", c("世界先進", "Vanguard International"), industries = "sc.Foundry")),
    list(e("南亞科", "tw", c("南亞科", "Nanya Technology", "Nanya"), industries = "sc.Memory")),
    list(e("華邦電", "tw", c("華邦電", "Winbond"), industries = "sc.Memory")),
    list(e("旺宏", "tw", c("旺宏", "Macronix"), industries = "sc.Memory")),
    list(e("瑞昱", "tw", c("瑞昱", "Realtek"), industries = "sc.IC_Design")),
    list(e("聯詠", "tw", c("聯詠", "Novatek"), industries = "sc.IC_Design")),
    list(e("群聯", "tw", c("群聯", "Phison"), industries = "sc.IC_Design")),
    list(e("世芯-KY", "tw", c("世芯-KY", "世芯", "Alchip"), industries = "sc.IC_Design")),
    list(e("創意電子", "tw", c("創意電子", "Global Unichip"), industries = "sc.IC_Design")),
    list(e("穩懋", "tw", c("穩懋", "Win Semiconductors"), industries = "sc.Foundry")),
    list(e("京元電子", "tw", c("京元電子", "京元電", "KYEC"), industries = "sc.Packaging")),
    list(e("欣興", "tw", c("欣興", "Unimicron"), industries = "ec.Hardware")),
    list(e("南電", "tw", c("南電", "Nan Ya PCB"), industries = "ec.Hardware")),
    list(e("台光電", "tw", c("台光電", "Elite Material"), industries = "ec.Hardware")),
    list(e("大立光", "tw", c("大立光", "Largan"), industries = "tech.Optoelectronics")),
    list(e("鴻海", "tw", c("鴻海", "鴻海精密", "Foxconn", "Hon Hai"), industries = "tech.Hardware")),
    list(e("廣達", "tw", c("廣達", "廣達電腦", "Quanta"), industries = "tech.Hardware")),
    list(e("和碩", "tw", c("和碩", "Pegatron"), industries = "tech.Hardware")),
    list(e("仁寶", "tw", c("仁寶", "Compal"), industries = "tech.Hardware")),
    list(e("緯創", "tw", c("緯創", "Wistron"), industries = "tech.Hardware")),
    list(e("英業達", "tw", c("英業達", "Inventec"), industries = "tech.Hardware")),
    list(e("華碩", "tw", c("華碩", "ASUS", "Asustek"), industries = "tech.Hardware")),
    list(e("宏碁", "tw", c("宏碁", "Acer"), industries = "tech.Hardware")),
    list(e("台達電", "tw", c("台達電", "台達電子", "Delta Electronics"), industries = "ec.Hardware")),
    list(e("國巨", "tw", c("國巨", "Yageo"), industries = "ec.Hardware")),
    list(e("友達", "tw", c("友達", "友達光電", "AUO", "AU Optronics"), industries = "tech.Optoelectronics")),
    list(e("群創", "tw", c("群創", "Innolux"), industries = "tech.Optoelectronics")),
    # --- Taiwan: telecom / transport / materials / financials ---
    list(e("中華電信", "tw", c("中華電信", "中華電", "Chunghwa Telecom"), industries = "tel.Telecom")),
    list(e("台灣大哥大", "tw", c("台灣大哥大", "台灣大"), industries = "tel.Telecom")),
    list(e("遠傳", "tw", c("遠傳", "遠傳電信", "Far EasTone"), industries = "tel.Telecom")),
    list(e("長榮海運", "tw", c("長榮海運", "長榮"), industries = "tr.Logistics_Shipping")),
    list(e("長榮航空", "tw", c("長榮航空", "長榮航"), industries = "tr.Airlines")),
    list(e("陽明海運", "tw", c("陽明海運", "陽明"), industries = "tr.Logistics_Shipping")),
    list(e("萬海", "tw", c("萬海", "萬海航運", "Wan Hai"), industries = "tr.Logistics_Shipping")),
    list(e("台塑", "tw", c("台塑", "台塑集團", "Formosa Plastics"), industries = "mat.Chemicals")),
    list(e("台塑化", "tw", c("台塑化", "Formosa Petrochemical"), industries = "en.Energy_OilGas")),
    list(e("中鋼", "tw", c("中鋼", "China Steel"), industries = "mat.Metals_Mining")),
    list(e("國泰金", "tw", c("國泰金", "國泰金控", "Cathay Financial"), industries = "fn.Insurance")),
    list(e("富邦金", "tw", c("富邦金", "富邦金控", "Fubon Financial"), industries = "fn.Insurance")),
    list(e("中信金", "tw", c("中信金", "中信金控", "CTBC"), industries = "fn.Banking")),
    list(e("兆豐金", "tw", c("兆豐金", "兆豐金控"), industries = "fn.Banking")),
    list(e("玉山金", "tw", c("玉山金", "玉山金控"), industries = "fn.Banking")),
    list(e("統一企業", "tw", c("統一企業", "Uni-President"), industries = "fmcg.Food_Beverages")),
    # --- United States: brand / platform customers (default_role is a prior) ---
    list(e("Apple", "us", c("Apple", "Apple Inc", "AAPL"), default_role = "customer", industries = "tech.Hardware")),
    list(e("Microsoft", "us", c("Microsoft", "Microsoft Corporation", "MSFT"), default_role = "customer", industries = "tech.Software")),
    list(e("Amazon", "us", c("Amazon", "Amazon.com", "AMZN"), default_role = "customer", industries = "ecr.Ecommerce_Retail")),
    list(e("Alphabet", "us", c("Alphabet", "Google", "GOOGL"), default_role = "customer", industries = "tech.Internet_Platform")),
    list(e("NVIDIA", "us", c("NVIDIA", "Nvidia", "NVDA"), industries = "sc.IC_Design")),
    list(e("AMD", "us", c("AMD", "Advanced Micro Devices"), industries = "sc.IC_Design")),
    list(e("Intel", "us", c("Intel", "INTC"), industries = "sc.IC_Design")),
    list(e("Qualcomm", "us", c("Qualcomm"), industries = "sc.IC_Design")),
    list(e("Broadcom", "us", c("Broadcom", "AVGO"), industries = "sc.IC_Design")),
    list(e("Micron", "us", c("Micron", "Micron Technology"), industries = "sc.Memory")),
    list(e("Texas Instruments", "us", c("Texas Instruments"), industries = "sc.IC_Design")),
    list(e("Analog Devices", "us", c("Analog Devices"), industries = "sc.IC_Design")),
    list(e("Marvell", "us", c("Marvell"), industries = "sc.IC_Design")),
    list(e("Applied Materials", "us", c("Applied Materials", "AMAT"), default_role = "upstream", industries = "sc.Equipment")),
    list(e("Lam Research", "us", c("Lam Research", "LRCX"), default_role = "upstream", industries = "sc.Equipment")),
    list(e("KLA", "us", c("KLA", "KLA Corporation", "KLAC"), default_role = "upstream", industries = "sc.Equipment")),
    list(e("ASML", "us", c("ASML", "ASML Holding"), default_role = "upstream", industries = "sc.Equipment")),
    list(e("Cisco", "us", c("Cisco", "Cisco Systems"), industries = "tech.Hardware")),
    list(e("Oracle", "us", c("Oracle"), industries = "tech.Software")),
    list(e("Salesforce", "us", c("Salesforce"), industries = "saas.SaaS_Cloud")),
    list(e("Adobe", "us", c("Adobe"), industries = "tech.Software")),
    list(e("Tesla", "us", c("Tesla", "TSLA"), default_role = "customer", industries = "auto.Automotive_EV")),
    list(e("Ford", "us", c("Ford", "Ford Motor"), industries = "auto.Vehicle_Manufacturing")),
    list(e("General Motors", "us", c("General Motors"), industries = "auto.Vehicle_Manufacturing")),
    list(e("JPMorgan", "us", c("JPMorgan", "JPMorgan Chase", "JPM"), industries = "fn.Banking")),
    list(e("Goldman Sachs", "us", c("Goldman Sachs"), industries = "fn.Investment_Banking")),
    list(e("Morgan Stanley", "us", c("Morgan Stanley"), industries = "fn.Investment_Banking")),
    list(e("Bank of America", "us", c("Bank of America"), industries = "fn.Banking")),
    list(e("BlackRock", "us", c("BlackRock"), industries = "fn.Asset_Management")),
    list(e("Berkshire Hathaway", "us", c("Berkshire Hathaway", "Berkshire"), industries = "fn.Conglomerate_Holding")),
    list(e("ExxonMobil", "us", c("ExxonMobil", "Exxon"), industries = "en.Energy_OilGas")),
    list(e("Chevron", "us", c("Chevron"), industries = "en.Energy_OilGas")),
    list(e("Pfizer", "us", c("Pfizer"), industries = "hc.Pharma")),
    list(e("Eli Lilly", "us", c("Eli Lilly"), industries = "hc.Pharma")),
    list(e("Johnson & Johnson", "us", c("Johnson & Johnson"), industries = "hc.Pharma")),
    list(e("UnitedHealth", "us", c("UnitedHealth", "UnitedHealth Group"), industries = "hc.Healthcare_Services")),
    list(e("Walmart", "us", c("Walmart"), default_role = "customer", industries = "retail.Brick_Mortar")),
    list(e("Costco", "us", c("Costco"), default_role = "customer", industries = "retail.Brick_Mortar")),
    list(e("Boeing", "us", c("Boeing"), industries = "ind.Aerospace_Defense")),
    list(e("Caterpillar", "us", c("Caterpillar"), industries = "ind.Machinery")),
    list(e("Visa", "us", c("Visa"), industries = "fn.Fintech")),
    list(e("Mastercard", "us", c("Mastercard"), industries = "fn.Fintech")),
    list(e("Coca-Cola", "us", c("Coca-Cola"), industries = "fmcg.Food_Beverages")),
    list(e("PepsiCo", "us", c("PepsiCo", "Pepsi"), industries = "fmcg.Food_Beverages")),
    list(e("Procter & Gamble", "us", c("Procter & Gamble"), industries = "fmcg.Household_Personal")),
    list(e("Netflix", "us", c("Netflix"), industries = "media.Entertainment")),
    list(e("Dell", "us", c("Dell", "Dell Technologies"), default_role = "customer", industries = "tech.Hardware"))
  )
}

#' Industry proper-noun packs keyed by industry_key (industry_standards.R).
#' No ticker-specific formula branches — vocabulary only.
ynow_fni_lexicon_industry_noun_packs <- function() {
  p <- .ynow_fni_pack_terms
  list(
    "sc.IC_Design" = p(c("IC設計", "晶片設計", "SoC", "ASIC", "射頻晶片", "IP授權", "NRE", "tape-out")),
    "sc.Foundry" = p(c("晶圓代工", "先進製程", "奈米製程", "晶圓", "良率", "foundry", "wafer")),
    "sc.Packaging" = p(c("封測", "先進封裝", "CoWoS", "覆晶", "打線", "OSAT", "InFO", "扇出型封裝")),
    "sc.Memory" = p(c("DRAM", "NAND", "HBM", "記憶體", "位元成長", "記憶體庫存")),
    "sc.Equipment" = p(c("半導體設備", "光阻", "光罩", "蝕刻", "沉積", "EUV", "黃光製程")),
    "tech.Software" = p(c("軟體授權", "授權金", "套裝軟體", "perpetual license")),
    "saas.SaaS_Cloud" = p(c("訂閱", "雲端", "ARR", "churn", "net retention", "SaaS")),
    "tech.Internet_Platform" = p(c("月活用戶", "廣告投放", "平台抽成", "take rate", "DAU", "MAU")),
    "tech.Hardware" = p(c("智慧型手機", "筆電", "出貨量", "消費電子", "BOM")),
    "ec.Hardware" = p(c("印刷電路板", "被動元件", "連接器", "電子零組件", "MLCC", "PCB")),
    "tech.Optoelectronics" = p(c("面板", "OLED", "LED", "偏光片", "顯示")),
    "tech.Electronics_Distribution" = p(c("電子通路", "零組件通路", "庫存週轉")),
    "tech.IT_Services" = p(c("資訊服務", "系統整合", "維運合約")),
    "fn.Banking" = p(c("存放款", "淨利差", "逾放比", "資產品質", "NIM")),
    "fn.Investment_Banking" = p(c("經紀手續費", "承銷", "投資銀行")),
    "fn.Insurance" = p(c("保費", "投資收益", "綜合率", "combined ratio")),
    "fn.Asset_Management" = p(c("管理資產", "管理費", "基金規模", "AUM")),
    "fn.Fintech" = p(c("支付", "金流", "數位帳戶")),
    "fn.Conglomerate_Holding" = p(c("金控", "控股公司")),
    "ecr.Ecommerce_Retail" = p(c("電商", "GMV", "履約")),
    "retail.Brick_Mortar" = p(c("同店銷售", "坪效", "門市")),
    "fmcg.Food_Beverages" = p(c("食品飲料", "通路鋪貨", "品牌")),
    "fmcg.Household_Personal" = p(c("家用品", "個護")),
    "fmcg.Health_Beauty" = p(c("健康美容", "美妝")),
    "lxg.Luxury_Fashion" = p(c("精品", "時尚")),
    "cons.Discretionary" = p(c("非必需消費", "選購品")),
    "cons.Restaurants" = p(c("同店客流", "餐飲")),
    "cons.Home_Living" = p(c("居家生活", "家具")),
    "cons.Sports_Leisure" = p(c("運動休閒", "戶外")),
    "auto.Vehicle_Manufacturing" = p(c("整車", "產銷", "車型")),
    "auto.Automotive_EV" = p(c("電動車", "動力電池", "續航", "EV")),
    "auto.Parts_Suppliers" = p(c("車用零組件", "車用電子", "Tier 1")),
    "auto.EV_Startups" = p(c("新創電動車", "交付量")),
    "hc.Healthcare_Services" = p(c("醫療服務", "就診量")),
    "hc.Pharma" = p(c("藥品", "學名藥", "藥證", "新藥")),
    "hc.Medtech" = p(c("醫材", "醫療器材")),
    "hc.Biotech" = p(c("臨床試驗", "生物相似藥", "授權金")),
    "ind.Machinery" = p(c("工具機", "設備訂單", "訂單出貨比")),
    "ind.Aerospace_Defense" = p(c("航太", "國防訂單", "交機")),
    "ind.Construction" = p(c("營建", "在建工程", "推案")),
    "ind.Conglomerate" = p(c("綜合企業", "轉投資")),
    "mat.Chemicals" = p(c("價差", "開工率", "石化")),
    "mat.Metals_Mining" = p(c("鋼價", "鐵礦", "金屬")),
    "mat.Textiles" = p(c("紡織", "纖維")),
    "mat.Paper_Packaging" = p(c("造紙", "包裝材")),
    "mat.Glass_Ceramics" = p(c("玻璃", "陶瓷")),
    "en.Energy_OilGas" = p(c("原油", "天然氣", "煉油", "日產量")),
    "en.Utilities" = p(c("電價", "售電", "用戶數")),
    "en.Renewables" = p(c("再生能源", "太陽能", "風電", "裝置容量")),
    "en.Environmental" = p(c("環保工程", "廢棄物處理")),
    "ag.Agriculture" = p(c("農產", "飼料", "原物料成本")),
    "tel.Telecom" = p(c("5G", "ARPU", "基地台", "電信用戶")),
    "tr.Logistics_Shipping" = p(c("運價", "貨櫃", "海運", "TEU")),
    "tr.Airlines" = p(c("載客率", "燃油成本", "航線")),
    "re.REIT" = p(c("租金", "出租率", "不動產")),
    "media.Entertainment" = p(c("串流", "內容授權", "訂戶")),
    "media.Gaming" = p(c("遊戲", "手遊", "流水")),
    "media.Advertising" = p(c("廣告主", "投放")),
    "bus.Professional_Services" = p(c("專業服務", "顧問案")),
    "hosp.Hotels_Travel" = p(c("住房率", "平均房價", "旅遊"))
  )
}

ynow_fni_lexicon_industry_nouns_for <- function(industry_key = "") {
  key <- as.character(industry_key %||% "")[1]
  if (!nzchar(key) || is.na(key)) return(list())
  packs <- ynow_fni_lexicon_industry_noun_packs()
  nouns <- packs[[key]] %||% list()
  lapply(nouns, function(n) {
    n$industry_key <- key
    n
  })
}

#' Explicit prior edges: trigger category × entity → preferred role.
#' Weights are engineering priors for the internal matrix, not UI scores.
ynow_fni_lexicon_association_priors <- function() {
  x <- .ynow_fni_pack_edge
  list(
    x("customer", "us:Apple", "customer", 1.75),
    x("order", "us:Apple", "customer", 1.55),
    x("customer", "us:Microsoft", "customer", 1.60),
    x("order", "us:Microsoft", "customer", 1.45),
    x("customer", "us:Amazon", "customer", 1.50),
    x("customer", "us:Alphabet", "customer", 1.50),
    x("customer", "us:Dell", "customer", 1.45),
    x("customer", "us:Tesla", "customer", 1.40),
    x("customer", "us:Walmart", "customer", 1.35),
    x("order", "us:NVIDIA", "customer", 1.25),
    x("supplier", "us:Applied Materials", "upstream", 1.80),
    x("supplier", "us:Lam Research", "upstream", 1.70),
    x("supplier", "us:KLA", "upstream", 1.65),
    x("supplier", "us:ASML", "upstream", 1.80),
    x("capex", "us:Applied Materials", "upstream", 1.50),
    x("capex", "us:ASML", "upstream", 1.50),
    x("supplier", "tw:鴻海", "upstream", 1.40),
    x("supplier", "tw:台積電", "upstream", 1.35),
    x("customer", "tw:台積電", "customer", 1.15),
    x("supplier", "tw:聯電", "upstream", 1.25),
    x("supplier", "tw:日月光", "upstream", 1.30)
  )
}

#' τ / δ / κ and kind weights. Fixed engineering defaults — not ML-trained.
ynow_fni_lexicon_matrix_calibration <- function() {
  list(
    tau = 0.80,
    delta = 0.18,
    kappa = 72,
    support_floor = 0.20,
    ui_hidden = TRUE,
    kind_weights = list(
      gazetteer = 1.40,
      industry = 1.22,
      heuristic = 0.62,
      mention = 1.00,
      constraint = 0.86,
      role_cue = 1.50,
      cooccur = 1.00,
      prior = 1.20,
      role_link = 1.18,
      stance_link = 1.00,
      industry_link = 1.12,
      default_role = 0.80,
      unknown_role = 0.22
    ),
    note = "Engineering heuristics for internal association scoring. Not shown in the UI."
  )
}
