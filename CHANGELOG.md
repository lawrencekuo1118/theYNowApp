## [Unreleased]

- zh-TW：Company 損益表／資產負債表／現金流量表與 YNOW 頁首新增一行財報基準標示，可一眼看出年報或累計、幣別、實際顯示單位與來源。台股 Company 表把原仟元說明併入此標示，並保留每股盈餘、股數、稅率等除外。合併或個體僅在來源確認時顯示。YNOW 仍只用年報、單位為完整金額；僅在確實丟掉累計期中欄時註明已排除。幣別跟畫面實際留下的幣別走，匯率換算失敗時不改標成顯示幣。
- en-US: Company Income Statement, Balance Sheet, and Cash Flow tables, plus the YNOW masthead, now show a one-line statement-basis label for annual vs cumulative, currency, the unit actually rendered, and source. TW Company tables fold the former thousands caption into that label and keep the EPS, share-count, and tax-rate exception. Consolidation appears only when the source confirms it. YNOW remains annual-only at full currency units and notes excluded interim columns only when those columns were actually dropped. Labels follow the currency left on the rendered figures when FX conversion cannot run.

## [v28.90] — 2026-12-23 · English UI without Chinese copy

- zh-TW：英文模式不再顯示中文介面文案，含台股財報科目、金額單位、About、YNOW 與報表；台股公司名稱改用英文法定名稱或常用英文名。顯示版號 v28.90、bundle 12980869（#876）。
- en-US: English mode no longer shows Chinese UI copy, including TW statement labels, unit captions, About, YNOW, and reports. TW company names use the English legal name or a common English name. Display v28.90; bundle 12980869 (#876).

## [v28.70] — 2026-11-23 · shinyapps boot without headless Chrome

- zh-TW：shinyapps Listen 路徑不再載入 pagedown／尋找 headless Chrome，避免「Cannot find headless Chrome after 20 attempts」（#802）。顯示版號 v28.70、bundle 12856577。
- en-US: Keep pagedown/Chrome off the shinyapps Listen path so boot no longer fails with “Cannot find headless Chrome after 20 attempts” (#802). Display v28.70; bundle 12856577.

## [v28.69] — 2026-11-23 · RI CF payout sync + Overviews in Settings tabs

- zh-TW：RI 主估值時 Yahoo 風格現金流股利同步不再把 `ri_payout` 清成 NA（#798）；各估值 Overview 併入 Settings 左側分頁（#799）。顯示版號 v28.69、bundle 12855589。
- en-US: Keep Yahoo-style CF payout runnable when RI is primary so `ri_payout` is not wiped to NA (#798); move valuation Overviews into the Settings left tab strip (#799). Display v28.69; bundle 12855589.

## [v28.68] — 2026-11-22 · Prospecting Industry mcap first-load stagger

- zh-TW：股票 Prospecting 首次開啟時，Industry mcap 在 catalog 與磁碟快照之後再排程／延後（#752）。顯示版號 v28.68、bundle 12854452。
- en-US: Stock Prospecting first-open staggers Industry mcap until after catalog and the disk snapshot (#752). Display v28.68; bundle 12854452.

## [v28.63] — 2026-11-22 · TW OTC／興櫃 Company KPI restore

- zh-TW：台股 OTC／興櫃在 Yahoo 看板後綴錯誤時，公司頁 KPI 條恢復可用；Market Price 為 N/A 時改用 Previous Close（#786）。顯示版號 v28.63、bundle 12853571。
- en-US: Restore the Company KPI strip for Taiwan OTC／興櫃 when the Yahoo board suffix is wrong; fall back to Previous Close when Market Price is N/A (#786). Display v28.63; bundle 12853571.

## [v28.62] — 2026-11-22 · Lazy-first guest gate, thin DCF shell, Financial Narrative offline banner

- zh-TW：訪客鎖定的懶載入分頁在工作階段尚不能開啟前不掛載、也不跑首次掛載（#784）。DCF 首份 HTML 仍保留 Search 自動填入（WACC、CAPM、FCF、兩階段）；Overview 圖、KPI 與 WACC 數值盒改到開啟分頁後才掛上。另含財務質性分析（#783）：shinyapps 只顯示「AI 服務未設定」離線橫幅，未設定 Docling／Ollama 正式環境。顯示版號 v28.62、bundle 12853360。Git 基準先前仍寫 v28.60；線上已是 v28.61（bundle 12833956，2026-11-17，尚無財務質性分析），故本次從線上版號 +0.01。
- en-US: Guest-locked lazy tabs stay idle until the session can open them, including the first-mount hook (#784). The DCF first HTML still keeps Search autofill (WACC, CAPM, FCF, two-stage); Overview plots, KPIs, and WACC value boxes mount after the tab opens. Also ships Financial Narrative Analysis (#783) as an offline banner only on shinyapps (AI service not configured). No Docling or Ollama production endpoints. Display v28.62; bundle 12853360. Git baseline still said v28.60 while live was already v28.61 (bundle 12833956, 2026-11-17, no narrative module), so this ship is +0.01 from that live label.

## [v28.60] — 2026-11-16 · Business Breakdown HQ/shared block removed

- zh-TW：業務拆解移除「共用與總部項目」區塊與相關 locale／JS 接線；訂單／主要供應商／主要市場維持（#781 / YN-133）。顯示版號 v28.60、bundle 12828033。
- en-US: Business Breakdown drops the Shared and Corporate Items block and its locale/JS wiring; orders / major suppliers / major markets stay (#781 / YN-133). Display v28.60; shinyapps bundle 12828033.

## [v28.59] — 2026-11-16 · DCF sensitivity and FCF table wait until the tab opens

- zh-TW：DCF 敏感度區塊改為 eager shell 之後的懶載入；FCF 預測表在開啟 DCF 後才掛上。WACC、CAPM、Beta 與 FCF 輸入仍在首份 HTML，Search 寫入不必先開分頁（#779）。顯示版號 v28.59、bundle 12827967。
- en-US: DCF sensitivity mounts after the eager shell. The FCF projection table mounts once DCF has been opened. WACC, CAPM, beta, and FCF inputs stay in the first HTML so Search can write them before the tab opens (#779). Display v28.59; shinyapps bundle 12827967.

## [v28.58] — 2026-11-16 · Search bare 1723 TW results

- zh-TW：直接輸入 1723（中鋼碳素）可搜尋命中；US 四碼 typeahead 優先台股宇宙、Home 搜尋改開個股並先畫官方名稱；yfinance 釘 0.2.66（#777 / TYA-131）。顯示版號 v28.58、bundle 12827887。
- en-US: Bare 1723 (China Steel Chemical) Search restored — US 4-digit typeahead prefers TW universe, Home Search opens Company and paints official name first; pin yfinance 0.2.66 (#777 / TYA-131). Display v28.58; shinyapps bundle 12827887.

## [v28.57] — 2026-11-16 · BBLab IV orders overflow + transcript chips

- zh-TW：業務拆解第 IV 節訂單溢位收斂、逐字稿 chip 換行（#775 / TYA-130）；顯示版號 v28.57、bundle 12827804。
- en-US: Business Breakdown section IV orders overflow containment and transcript chip wrap (#775 / TYA-130). Display v28.57; shinyapps bundle 12827804.

## [v28.56] — 2026-11-16 · BBLab section V cards layout

- zh-TW：業務拆解第 V 節「各事業簡化財報」卡片回到 section-body（TYA-126 / #774）；修正 #769 `header_extra` 誤吃 unnamed body。顯示版號 v28.56、bundle 12827664。
- en-US: Business Breakdown section V Business cards return to section-body (TYA-126 / #774); fixes #769 `header_extra` stealing unnamed body. Display v28.56; shinyapps bundle 12827664.

## [v28.55] — 2026-11-16 · BBLab group cost & segment profitability

- zh-TW：業務拆解群組成本歸因與分部獲利能力（#772 / TYA-129）；顯示版號 v28.55、bundle 12827534。
- en-US: Business Breakdown group cost attribution and segment profitability (#772 / TYA-129). Display v28.55; shinyapps bundle 12827534.

## [v28.54] — 2026-11-16 · BBLab Reconciliation header button

- zh-TW：業務拆解第 III 節標題列改為「對帳」按鈕開啟對帳（TYA-123 / #769）；並含 master 上 #767 歷次法說會逐字稿目錄與多選。
- en-US: Business Breakdown section III header opens Reconciliation from a header button (TYA-123 / #769). Also ships master #767 past earnings-call transcript catalog + multi-select.

## [v28.53] — 2026-11-16 · Wave-2 readiness shells + MOS假設台灣用語

- zh-TW：DDM／RI／P/B／NAV／SOTP 試算就緒輸入改為各頁簽 eager shell（首份 HTML 即綁定），圖表／Overview 懶載入；Lite Smart Analysis／Home 自動試算不必先開 Full-only 分頁。另：MOS假設分頁改用台灣投資界說法（情境區間、決策檢核門檻、部位分級）；MOS／FV／HFV／Bear／Base 維持英文專有名詞。
- en-US: DDM / RI / P/B / NAV / SOTP readiness inputs stay in an eager per-tab shell; overview and charts lazy-mount so Lite auto-calc works without opening Full-only tabs. Also ships MOS Assumptions zh-TW Taiwan investment-desk wording (情境區間／決策檢核門檻／部位分級). Formal English finance terms stay English.

## [v28.52] — 2026-11-16 · BBLab Start analysis feedback + live-folder align

- zh-TW：業務拆解「Start analysis」不再靜默無反應（狀態列／情境組）；GitHub 活動線資料夾改為 **`app_28.0/`** 對齊顯示整階 v28；root README 同步至 v28.52。
- en-US: Business Breakdown Start analysis shows status/context (no silent no-op). Live GitHub folder renamed **`app_27.0/` → `app_28.0/`** to match display major v28; root README synced to v28.52 / bundle 12825827.

## [v28.47] — 2026-11-12 · Redirecting holds through post-login busy gaps

After sign-in, the header stays on **Redirecting…** / **重新導向中…** across shiny idle gaps until a quiet idle after the destination tab matches (YN-125 / #742). Prior busy-only end cleared too early mid-restore.

## [v28.46] — 2026-11-12 · Lazy-tab session crash / MOS reconnect loop

- zh-TW：修正 YN-123 懶載入 `builders = list(...)` 在 `rel_mult_rev` 後多一個逗號，R 會以「argument 20 is empty」中止每次工作階段；瀏覽器不斷重連 WebSocket，登入後 MOS Assumptions 看起來像資源一直載入。亦含 #738 MOS Assumptions 繁中套用。
- en-US: Remove the trailing comma after `rel_mult_rev` in the lazy-tab `builders = list(...)` from YN-123. R aborted every session with `argument 20 is empty`, so the browser looped on websocket reconnect and MOS Assumptions looked like it never finished loading after sign-in. Also ships #738 MOS Assumptions zh-TW applyUiLocale.

## [v28.41] — 2026-11-09 · Company cloud keeps company names

- zh-TW：全球預測 Company 的文字雲只留公司主題卡的名稱（與卡片相同的公司名；卡片本身以代碼為標題時才顯示該代碼）。結果詞、日期、動詞、問句，以及沒有公司鍵的事件標題卡都不進雲。點選公司名仍捲到該公司的圖。
- en-US: The Global Prediction Company cloud lists only company-card names — the same label as that company's theme card, or the ticker when the card itself is titled with the ticker. Outcomes, dates, verbs, question text, and event-title cards with no company key stay out. Clicking a name still scrolls to that company's chart.

## [v28.40] — 2026-11-09 · Global Prediction themes follow the crawl

- zh-TW：全球預測的主題卡只在 Kalshi／Polymarket 擷取結果有對應市場時出現。Economic／Finance 的標題用該次擷取的事件名稱。Company 仍是一家公司一張卡，標題用市場文字裡的公司名；對不到公司的市場改以事件名稱自成一張卡。沒有市場就留白。圖表排版、關鍵字雲、Daily／Hourly 篩選不變。介面固定文字維持 en-US／zh-TW；市場標題沿用來源文字。
- en-US: Global Prediction shows a theme card only when the Kalshi or Polymarket fetch returned markets for it. Economic and Finance titles are the fetched event names. Company stays one card per company, titled with the company name as written in those markets. A market with no company is its own card, named from the event. No markets means the existing empty line. Chart layout, the keyword cloud, and the Daily/Hourly filters stay. Chrome stays en-US and zh-TW. Market titles stay in the crawl language.

## [v28.39] — 2026-11-09 · Global Prediction drops disclaimer paragraphs

- zh-TW：全球預測拿掉與使用或評估投資無關的說明段（版塊介紹、群眾智慧、對照方式、風險警語、「兩市群眾一致」的參與者說明，以及資料來源說明段）。圖表、更新報價、關鍵字雲與主題卡保留。兩市簡單平均只留短標籤。
- en-US: Global Prediction no longer shows the board intro, wisdom-of-crowds note, venue-mapping note, caution, participation disclaimer, or source-line paragraph. Charts, Refresh quotes, the keyword cloud, and theme cards stay. The two-venue simple mean keeps a short label.

## [v28.38] — 2026-11-09 · Company board keyword cloud

- zh-TW：全球預測 Company 在「更新報價」列之下、資料來源與第一張預測圖之上，顯示由已載入公司市場抽出的關鍵字雲（公司名、代碼、短結果與重複主題詞）。點選關鍵字會捲到第一張對應的公司主題圖；沒有對應圖就不動。沒有公司市場時如實留白。Economic／Finance 不顯示。
- en-US: Global Prediction Company shows a keyword cloud under the Refresh quotes row and above the data-source line and the first prediction chart. Words come from the company markets already loaded (names, tickers, short outcomes, and repeated topic words). Clicking a keyword scrolls to the first matching company chart; no match does nothing. An empty company set stays blank. Economic and Finance do not show the cloud.

## [v28.37] — 2026-11-08 · Company board matches Economic theme layout

- zh-TW：全球預測 Company 改與 Economic 相同主題卡＋圖表格線排版，每家公司一張卡（標題為公司名），不再用單一 Big Tech 卡內 Kalshi｜Polymarket 左右分欄。
- en-US: Global Prediction Company now uses the same theme-card + chart-grid layout as Economic, with one card per company (company name as title), instead of a single Big Tech card with Kalshi|Polymarket columns.

## [v28.36] — 2026-11-08 · Header shows Redirecting through sign-in restore

- zh-TW：登入後、以及工作階段還原先前分頁的載入期間，黑色頁首標題維持 **重新導向中…**。不再在 shiny 忙碌時回到金色的 The YNow App 版號。版號在忙碌結束後恢復。
- en-US: After sign-in, and while a session restores the prior tab, the black header title stays **Redirecting…** for the whole Shiny busy stretch. It no longer falls back to the gold The YNow App version string while the app is still loading. The version title returns after busy clears.

## [v28.35] — 2026-11-08 · Company board: Kalshi and Polymarket Big Tech

- zh-TW：全球預測 Company 改為 Kalshi「Big Tech & Business」全部未結市場，加上 Polymarket Big Tech（Active、各排序聯集）。兩邊都排除 Daily／Hourly。同一公司左右並排（左 Kalshi、右 Polymarket）；只有一邊有資料時，另一邊留白。
- en-US: Global Prediction Company now lists every open Kalshi Big Tech & Business market and the Polymarket Big Tech Active catalog (union of sorts). Daily and Hourly are excluded on both. The same company is shown side by side (Kalshi left, Polymarket right); a one-venue company keeps an honest empty column.

## [v27.82] — 2026-11-04 · 模型財年完整性與 Lite 圖表

- zh-TW：以共用「公式 × 財年」登錄表驗證所有估值必要財報參數；缺值時一次補查舊快取與原始來源，只接受同公司、同財年、同幣別資料。仍有缺值的公式會列出缺項並停止計算及圖表，不再以 TTM、其他年度或其他模型欄位替代。Lite 的預測預設維持自動套用並標示假設；Full 人工補值綁定目前公司及財年。
- en-US: Validate every valuation formula through a shared formula-by-fiscal-year registry. Recover all gaps as one request from the statement cache and original provider, accepting only the same issuer, fiscal endpoint, and currency. Formulas with unresolved facts list every gap and produce no valuation or chart. Lite keeps disclosed forecast defaults; Full manual facts are scoped to the current issuer and fiscal year.
- Evidence: [model fiscal-integrity and Lite valuation report](docs/fixes/2026-11-02-model-fiscal-integrity/REPORT.md).

## [v27.81] — 2026-11-03 · Supply chain and orders conclusion report

### en-US
- Business Breakdown harvest now seals a status-only **supply chain and orders** note from the latest TW/US earnings text plus filing concentration presence.
- The note opens when harvest finishes (orders / suppliers / customers stance + cites). Start analysis still opens disclosed amounts, the source stack, and the cross-check.
- TW runs mount one earnings chrome slot (no duplicate US heading). Amounts are never invented.

### zh-TW
- 業務拆解擷取最新台／美法說與財報集中表後，產出僅狀態的**供應鏈與訂單**結論。
- 擷取完成即可見（訂單／主要供應商／主要客戶語氣＋原文摘錄）。點選開始分析後才展開已揭露金額、來源層與交叉驗證。
- 台股路徑只掛一組法說區塊（不再重複美股標題）。金額不推估。

## [v27.80] — 2026-11-03 · Cut earnings-context fluff in order research

- zh-TW：業務拆解「來源、交叉驗證與法說會脈絡」只保留訂單／主要供應商／主要客戶相關線索（含資訊更新日期、可信度、有貢獻來源與有數值的交叉驗證）；移除法說開場摘錄、方法論長文、今後發展／ESG、閒置來源層、空白交叉驗證列與次層論文式說明；訂單焦點擷取略過「不是接單」／客戶庫存等雜訊句。
- en-US: Business Breakdown Sources / cross-check / call-context keeps only order, supplier, and customer cues (updated date, credibility, contributed sources, finite cross-check values). Drops greeting excerpts, methodology walls, outlook/ESG, idle source tiers, blank cross-check rows, and secondary-layer essays. Order-focus harvest skips negation and channel-inventory fluff.
- Evidence: order-research meta HTML regression + keyword negation checks; docs `earnings-context-fluff.md`.

## [v27.79] — 2026-11-03 · Company Overview「公司簡介」zh-TW body

- zh-TW：個股 Company Overview 營運摘要不再只顯示 Yahoo 英文 `longBusinessSummary`；台股優先 Yahoo TW「主要經營業務」（台灣繁體），其餘以 en→zh-TW 翻譯並套用台灣投資界用詞過濾；失敗則保留英文。Sector／Industry 標籤維持正式英文。
- en-US: Under zh-TW locale, Company Overview business-summary body is Traditional Chinese (Yahoo TW「主要經營業務」for TW tickers; otherwise translated with Taiwan desk filter). English fallback on failure. Sector/Industry labels stay formal English.
- Evidence: PR #619; `app_27.0/tests/test_company_overview_zh_tw_summary.R`; docs `company-intro-zh-tw.md`.

## [v27.78] — 2026-11-03 · Vine KPI frame wraps box edge

- zh-TW：財報屬性關鍵指標藤蔓外框改以 CSS **border-image 九宮格**貼齊 KPI 儲存格矩形邊線（不再整圖拉伸）；短卡 FS 用較薄邊帶；內部維持透明。
- en-US: Focus-KPI vine foliage uses CSS **border-image** 9-slice so the frame tracks the cell perimeter on any aspect ratio (no full-bleed stretch). Thinner band on short Finance Summary cards; interior stays transparent.
- Evidence: PR #617; `app_27.0/tests/test_vine_kpi_frame.R`; docs `vine-frame-wrap-fix.md`. Bundle 12772042.

## [v27.77] — 2026-11-03 · Vine foliage focus-KPI frame

- zh-TW：個股頁財報屬性關鍵指標外框改為使用者手繪**藤蔓／葉片矩形邊框**（白底去背、僅邊框、內部透明）；移除橘金 SVG／漸層填色光暈。圖例文案改「藤蔓 · …」／「Vine · …」。
- en-US: Replace the Company-page animated orange-gold focus-KPI frame with the user’s vine/foliage hand-drawn rectangular border (white keyed to transparency; border-only; hollow interior). Remove gold SVG / gradient wash. Legend copy → “Vine · …” / 「藤蔓 · …」.
- Evidence: `app_27.0/tests/test_vine_kpi_frame.R`; docs `vine-kpi-frame.md`.

## [v27.76] — 2026-11-02 · Gold KPI frame border-only

- zh-TW：財報屬性關鍵指標金框改為**僅外框／邊線光暈**（透明內部），不再以半透明橘金填滿整個 KPI 儲存格；內容背景可讀。`pointer-events: none` 維持。
- en-US: Focus-KPI animated gold frame is **perimeter-only** (hollow mask-composite ring); no opaque/semi-opaque fill over the cell background. Content stays readable; overlays remain `pointer-events: none`.
- Evidence: PR #613; `app_27.0/tests/test_gold_kpi_animated_frame.R`. Bundle 12770339.

## [v27.73] — 2026-11-02 · Remove Lite auto-model blurb

- zh-TW：移除 Lite 智慧分析複合合理價狀態上方冗餘說明段（「依股票性質自動判別主／副模型…不開放手動模型設定」）及 en-US 對應文案；刪除未再使用的 `smart_page_sub` locale。其他 Lite UI／自動試算行為不變。
- en-US: Remove the redundant Lite Smart Analysis explanatory paragraph above composite fair-value status (and its en-US twin); drop unused `smart_page_sub` locale keys. Other Lite UI and auto-calc behavior unchanged.
- Evidence: PR #605; `app_27.0/tests/test_lite_mode_ui.R`. Bundle 12769382.

## [v27.72] — 2026-11-02 · Lite applied assumptions as footnotes

- zh-TW：Lite「已套用假設數值」說明（WACC、ri_payout、ri_roe 等）改為估值／模型分頁底部註解樣式，不再出現在控制項旁或智慧分析中段 alert。缺漏參數欄位提示維持原位。en-US + zh-TW 標題已登錄。
- en-US: Move Lite “Assumed value applied by Lite” disclosures (WACC, ri_payout, ri_roe, and similar) to annotation-style footnotes at the bottom of the valuation/model tab. Missing-parameter field hints stay beside inputs.
- Evidence: PR #604; `app_27.0/tests/test_parameter_completeness.R`, `test_lite_mode_ui.R`. Bundle 12769359.

## [v27.62] — 2026-11-02 · Lite DCF Base with disclosed WACC

- zh-TW：Lite 智慧分析在僅有已揭露的假設 WACC（尚未算出 calculated WACC）時，silent DCF 仍會試算並顯示 Bear／Base／Bull；Full 維持等待估算 WACC。修正 AAPL 等主模型為 DCF 時 Base 空白的問題。
- en-US: Lite Smart Analysis silent DCF now proceeds with the disclosed UI/default WACC when calculated WACC is still NA, so Bear/Base/Bull populate. Full still waits for calculated WACC.
- Evidence: PR #584; regression in `app_27.0/tests/test_parameter_completeness.R`.
## [v27.61] — 2026-11-01 · Lite 智慧分析自動套用預設

- zh-TW：Lite 智慧分析自動套用可用的預設預測假設並在參數回傳後重新試算，不再要求前往 Full 補填。修正 RI 永續成長率預設來源及延後財報更新清除預設值後不重套的問題；畫面與 PDF 標示已採用的假設數值。Full 維持人工確認，實際財報缺漏不造值。
- en-US: Apply available forecast defaults automatically in Lite Smart Analysis and recalculate after input updates settle. Fix the RI terminal-growth default and reapply assumptions cleared by late source refreshes. Disclose applied assumptions on screen and in PDF reports; retain Full's manual workflow and preserve missing financial facts.
- Evidence: [Lite Smart Analysis regression report](docs/fixes/2026-11-01-lite-smart-defaults/REPORT.md).

## [v27.60] — 2026-10-30 · 台股搜尋

- zh-TW：修正台股搜尋失敗後持續停留 yfinance 的 session／進度清理問題；升級 managed Python 相依套件並限制 Summary 等待時間。公司全稱先由官方清單顯示，支援 `7772-TWO` 等連字號板別輸入，修正二進位市場快取綁定與失敗 Summary 快取。
- en-US: Preserve the originating Shiny session in deferred searches, close failed-search progress, upgrade managed Python support, and bound Summary requests. Resolve Taiwan company names before Yahoo, accept hyphenated board suffixes, and fix binary cache bindings and failed-quote caching.
- Evidence: [Taiwan search regression report](docs/fixes/2026-10-30-tw-search/REPORT.md).

## [v27.59] — 2026-10-30 · 財務參數來源稽核

- zh-TW：統一台美市場各模式的財報科目引用、財年、幣別及普通股請求權；修正 WACC 混合幣別、DCF 模式不同步及跨 session 市場／FX 污染。必要資料缺值維持 NA。Lite 直接套用可靠建議並標示假設數值，Full 保留人工補填；PDF 列出已套用假設。
- en-US: Align accounting definitions, fiscal periods, currencies, and common-equity claims across valuation models. Fix mixed-currency WACC, DCF scenario drift, and cross-session market/FX contamination. Preserve missing financial facts; Lite applies available references with explicit assumption disclosures in fields and PDF reports.
- Evidence: [parameter-source audit](docs/audits/2026-10-30-parameter-sources/REPORT.md), including 112 base mode combinations, 3,136 accounting checks, limitations, and reproducible tests.

## [v27.58] — 2026-10-30

### Fixed
- en-US: Ticker PDF downloads tolerate unavailable FCF charts and use the screen's primary model, including TPEx partial-statement RI/P/B and NAV. Missing Fair Value no longer falls back to an unrelated DCF price. Each download uses its own temporary files.
- zh-TW：個股 PDF 報告在缺少 FCF 圖時仍可產出，並沿用畫面主模型，涵蓋櫃買部分財報的 RI／P/B 與 NAV。缺少 Fair Value 時，不再改用無關的 DCF 價格；每次下載使用獨立暫存檔。

### Tests
- Offline report regressions cover US/TW, Full/Lite, en-US/zh-TW, and missing financial statements. Optional real PDF checks: `YNOW_REPORT_TEST_PDF=1 Rscript app_27.0/tests/test_report_download.R` (requires pagedown and Chrome/Chromium).

## [v27.56] — 2026-10-26

### Fixed
- Inspiration Gallery images load again. The bundled catalog is `gallery_catalog.json`. rsconnect ignores every `manifest.json`, so that file never reached shinyapps.io and the homepage image stayed empty.

### Notes
- en-US: Bundle **12740902**. PR [#569](https://github.com/lawrencekuo1118/theYNowApp/pull/569). Homepage legal row is unchanged.
- zh-TW：靈感藝廊圖片恢復顯示。目錄檔改為 `gallery_catalog.json`，避免 rsconnect 略過每個 `manifest.json` 而讓首頁圖片空白。Bundle **12740902**。首頁免責聲明與登入列位置不變。

## [v27.55] — 2026-10-26

### Changed
- Homepage disclaimer sits under the option cards and above the divider.
- Sign in · Register is back on the same row, to the left of About · Privacy. The inspiration gallery stays under that row.

### Notes
- en-US: Bundle **12739165**. PR [#568](https://github.com/lawrencekuo1118/theYNowApp/pull/568).
- zh-TW：免責聲明移到選項按鈕下方、分隔線正上方。登入與註冊回到「關於 · 隱私權」左側同一列。靈感藝廊仍在該列下方。Bundle **12739165**。

## [v27.54] — 2026-10-26

### Changed
- Sidebar and top banner black backgrounds are solid again. The opacity gradient (sidebar bottom→top, banner left→right) is removed. Desktop Taiwan header still uses the ROC flag.

### Notes
- en-US: Wordmark strip stays solid black. Vein strokes on the banner are unchanged.
- zh-TW：側邊欄與置頂橫幅回復實心黑底，不再使用透明漸層。桌面台股頁首仍為國旗。

## [v27.44] — 2026-10-25

### Changed
- Earnings-call analysis **order-focus**: surface only **主要供應商 / 訂單 / 主要客戶** (status-only) into 業務拆解 → order-research; tone / CapEx / bridging stay internal.
- Analysis axis = **newest** published transcript/memo/deck; TW stack Fugle → FinmoConf; US licensed → SEC → SA last-resort.
- Order-focus block shows **資訊更新日期 / Information updated** (source event date preferred).

### Notes
- en-US: Bundle **12736686**. PR #542. Never invents amounts; honest empty; skips CT steps 1 & 5.
- zh-TW：Bundle **12736686**。法說分析只摘錄主要供應商／訂單／主要客戶；以最新一期來源為軸；顯示資訊更新日期。

## [v27.43] — 2026-10-25

### Changed
- Global Prediction charts group by **company / proposition**: same proposition with different answers → one multi-line Yes% chart; Company board uses company blocks; 3-up (1:1:1) grid; drop redundant last-print / venue quote lists. Venue chrome cues kept on the plot.

### Notes
- en-US: Bundle **12736642**. Feature [#541](https://github.com/lawrencekuo1118/theYNowApp/pull/541).
- zh-TW：Bundle **12736642**。全球預測依公司／命題分組多線圖與三欄格線；移除圖下報價清單。

## [v27.42] — 2026-10-25

### Fixed
- System admin Item locks **Currently restricted** for **All users** / **Only guests**: empty ACL no longer shows “Nothing is restricted”. Default freemium `guest_menu_lock` sidebar tabs are listed (Freemium / 預設訪客). Remove-apply stays ACL-only.

### Notes
- en-US: Bundle **12736608**. Display merge only; membership unlock evaluation unchanged.
- zh-TW：Bundle **12736608**。僅狀態顯示合併預設訪客鎖定；解除限制仍只讀 ACL 列。

## [v27.41] — 2026-10-25

### Added
- Internal earnings-call **keyword lexicon + extractors** (zh-TW / en-US) for 法說會逐字稿／簡報: presentation number layers, CapEx cues, Q&A bridging/follow-up, tone score 1–5, keyword-DB template fields, reading traps 1–3.
- Compact status block under 業務拆解 → order-research (tone / guidance cue / tokens / CapEx / traps).

### Notes
- en-US: Bundle **12736588**. Skips framework steps 1 (full-text map) and 5 (Equity Story). Never invents amounts. Wired into Fugle / FinmoConf / US / SA fetch paths.
- zh-TW：Bundle **12736588**。略過全文地圖速讀與股票故事敘事；語氣量表與關鍵語句訊號為狀態摘錄，非買進訊號。

## [v27.40] — 2026-10-25

### Changed
- Global Prediction per-market plotly charts restyled to **Kalshi / Polymarket** live market-page cues (right Yes% axis, muted H-grid, brand line + soft fill, Chance header, source watermark). Still one chart per market.

### Notes
- en-US: Bundle **12736552**. Refs: Kalshi KXBRPRES-26; Polymarket Fed rate cuts 2026. No invented series.
- zh-TW：Bundle **12736552**。線圖視覺對齊 Kalshi／Polymarket 市場頁（右側 Yes%、淡水平格線、品牌色線＋淡填色、Chance 標題）；仍是一市場一圖。

## [v27.39] — 2026-10-25

### Changed
- Global Prediction: **one plotly Yes-probability line chart per prediction market** (stacked under each theme). Do not overlay Kalshi + Polymarket or multiple markets on one theme plot.

### Notes
- en-US: Bundle **12736267**. `gp_build_theme_market_charts()` stacks per-market charts; honest empty when no series.
- zh-TW：Bundle **12736267**。同一主題下每個預測市場各自一條 Yes 機率線圖，不再合併疊圖。

## [v27.38] — 2026-10-25

### Added
- System admin Item locks **Apply to**: **Only guests** / **僅訪客** (store `__guests__`; guests only — signed-in users unaffected).

### Changed
- Apply to order: **All users** → **Only guests** → **Selected user(s)**; default **All users**.

### Fixed
- Remove restriction for All users / Selected user(s): stale `ynow_access_item` after `renderUI` selectize recreate no longer blocks clear (`access_not_restricted`).

### Notes
- en-US: Bundle **12736243**. Guest-only rows merge for guests only; signed-in self-view preview excludes `__guests__`. YN-17 sticky ATX empty `unlock_type` unchanged.
- zh-TW：Bundle **12736243**。套用對象新增僅訪客；解除限制在所有使用者／選定使用者亦可正常清除。YN-17 未結案。

## [v27.37] — 2026-10-25

### Changed
- Global Prediction Economic / Finance / Company boards: primary views are native **plotly** Yes-probability **line charts** (Kalshi candlesticks + Polymarket CLOB history). Honest empty when no series.

### Notes
- en-US: Bundle **12736189**. `plotly::plot_ly` only (no ggplotly). Compact last-print links remain secondary. Prefs kept: no Ticker/Yahoo chrome on GP; sidebar ATX → GP above dashed separator.
- zh-TW：Bundle **12736189**。全球預測三大版塊主畫面改為 Yes 機率線圖；無序列時誠實空白，絕不捏造。保留無 Ticker／Yahoo 產業列；側欄順序 ATX→全球預測。

## [v27.35] — 2026-10-25

### Changed
- Global Prediction tab: hide shared **Ticker / Stock Code** input and **industry info from Yahoo** bar (same product intent as Snapshot).

### Notes
- en-US: Bundle **12736078**. Shared `.ynow-stock-chrome` excluded when `sidebar_tabs == global_prediction`; no GP-local ticker/Yahoo widgets.
- zh-TW：Bundle **12736078**。全球預測分頁不再顯示 Ticker／Stock Code 與 Yahoo 產業資訊列（與 Snapshot 相同產品意圖）。

## [v27.34] — 2026-10-25

### Fixed
- Sidebar default order: **Global Prediction** sits immediately under **Asset Transmission Root**, above the Blue Chip dashed separator (same main section — not the About/Settings foot). Heal missing / legacy end-slot GP in saved orders.

### Notes
- en-US: Bundle **12736033**. Labels unchanged (`Global Prediction`). Explicit mid-menu GP placements kept.
- zh-TW：Bundle **12736033**。全球預測預設緊接資產傳導根系之下、虛線區隔線以上；既有儲存順序缺項／舊版尾端插槽會癒合到 ATX 之後。

## [v27.33] — 2026-10-25

### Fixed
- In-session sign-in stay-on-tab: after password, OAuth, or gate Sign-in success, remain on the current sidebar/foot tab — do not jump to Home / Model Dashboard. Durable last-tab restore stays for browser resume only.

### Notes
- en-US: Bundle **12736001**. `chrome_tab` wins over durable `last_ui_surface` on modal/OAuth login; resume path unchanged.
- zh-TW：在任一頁登入成功後留在該分頁（含鎖定閘的 Sign-in）；跨瀏覽器再開仍還原上次畫面。

## [v27.32] — 2026-10-25

### Added
- Global Prediction standalone sidebar (#519): Economic / Finance / Company boards (Kalshi + Polymarket; Eco/Finance monthly+; Company TW/US listed). Full guest lock; Lite omit. Gate feature id `gp`.

### Notes
- en-US: Bundle **12735936**. Crowd-implied probabilities only — not Fair Value, not a buy signal.
- zh-TW：全球預測獨立側欄分頁；Economic／Finance／Company 三大版塊；群眾隱含機率，不是 Fair Value，也不是買進訊號。

## [v27.31] — 2026-10-25

### Fixed
- Model Dashboard SGR KPI row (#516): **SGR** and **Current configured g (near-term)** value boxes are full-width 1:1 side-by-side, matching **Summary β** | **產業預設 β** (no centered 168px mini-squares).

### Notes
- en-US: Bundle **12735896**. Hosts match Beta Overview (`col-sm-6` + bare `small-box`); stretch CSS fills half-row columns.
- zh-TW：SGR／近端 g 數值框改為滿版並排 1:1，與 Summary β／產業預設 β 同款；移除置中小方塊版面。

## [v27.30] — 2026-10-25

### Fixed
- System admin enter clears self-view (#513): no Exit self-view / mode reminder until Guest, Signed-in, or Omniscient is applied; Signed-in control restored on the control panel.

### Changed
- System admin Controls / Audit Log tabs (#513): match Company FINANCIAL REPORT chrome (`nav-tabs` + gold top border under `.ynow-sysadmin-ops-tabs`).

### Notes
- en-US: Bundle **12735842**. Enter leaves `self_view=none`; tab pills replaced with FS-style tabs.
- zh-TW：進入系統管理後預設已離開自我檢視；Controls／Audit Log 小頁籤對齊 Company 財報金頂條樣式。

## [v27.24] — 2026-10-24

### Added
- Global Prediction freshness crawl (#494): quote TTL 3m / discovery TTL 15m on fast cache; hard rescan on tab open, focus, TW↔US mode switch, manual refresh; soft periodic while visible; drop expired contracts and reclassify into `breadth_tier` (macro → single-stock). TW/US registries, FEEX honest-empty, Galton/selection-bias framing.

### Notes
- en-US: Time-bound themes (FOMC, CPI, elections) must not stick on the 24h statement cache; never invent Yes probs; fail closed / honest empty per venue.
- zh-TW：具時效性的預測主題必須主動重掃；即時報價走快取短 TTL；結算／過期合約剔除後再依 breadth_tier（總體→個股）重分類；不捏造機率；各交易所失敗時誠實空白。

## [v27.29] — 2026-10-25

### Fixed
- Macro / 總體經濟 lazy mount (#511): deferred `on_first_mount` now restores Shiny reactive domain via `withReactiveDomain`, so `macro_market_server` registers and index KPIs, Rf/YNOW/HTCDI, and concept cloud paint again.

### Notes
- en-US: `later::later` had dropped `getDefaultReactiveDomain()`; nested Macro `uiOutput`s stayed empty/`recalculating`. Bundle **12735587**.
- zh-TW：懶載入掛載時補回 Shiny session 反應域，總體經濟指數卡／Rf／YNOW／HTCDI／概念雲恢復正常繪製。

## [v27.23] — 2026-10-24

### Changed
- Post-login ACL lock gate (#495): signed-in users who click still-locked items see FYN spend / Account points top-up actions instead of the guest Sign-in / Register clone. Guests keep Sign-in.

### Notes
- en-US: GateMode `spend` when `unlock_type=points` with a positive cost; otherwise `topup` for sticky / NULL / conditional / zero-cost. Spend credits FYN and marks `acl-unlock:<item_id>`.
- zh-TW：已登入仍鎖住的項目改顯示 FYN 花費／帳戶點數儲值，不再複製訪客「登入」閘；訪客維持登入／註冊。`spend` 僅在 points 解鎖且費用 > 0；其餘走 `topup`。

## [v27.22] — 2026-10-24

### Added
- Global Prediction / 全球預測 under Asset Transmission Root (#492): Kalshi + Polymarket crowd-implied probabilities for Macro/ATX themes (Fed, CPI, recession, equities, Treasury), side-by-side with brand colors `#00D66C` / `#2E5CFF`, agree/diverge, labeled simple mean, wisdom-of-crowds framing.

### Notes
- en-US: Crowd panels are not Fair Value and not a buy signal; desk/model vs crowd-priced contrast; honest empty when feeds are blocked. Fast-cache live quotes.
- zh-TW：群眾報價≠ Fair Value、≠買進訊號；桌邊／模型觀點與群眾定價並排對照；資料被擋時誠實空白。即時報價走快取層。

## [v27.21] — 2026-10-24

### Fixed
- Brand chrome after Search (#489): company full name and LAST PRICE / MARKET CAP / EPS (TTM) icons again use the ticker’s logo primary palette. Tint is scheduled from Search phase1b (not gated on financials), empty logo lookups are not kept in the 24h slow cache, and header KPI CSS yields to brand fills when present.

### Notes
- en-US: Same extractor as 業務拆解 chart brand colors (`cached_get_corp_logo_colors`). Fallback remains gray name + YNow logo-green icons when logo colors are unavailable.
- zh-TW：與業務拆解圖表同一套公司 logo 主色來源；擷取失敗時公司名維持灰字、報價 KPI 圖示維持 YNow logo 綠。

## [v27.20] — 2026-10-24

### Changed
- en-US: **Ownership Structure Analysis** moves into Company → FINANCIAL REPORT → **Board / CB**, immediately below **Convertible bonds — dilution**; standalone OWNERSHIP STRUCTURE tabBox removed. Lite + Full kept (Lite shows Board / CB only among FINANCIAL REPORT tabs).
- zh-TW: **股權結構分析**併入 **董監／可轉債（Board / CB）**小頁籤，置於可轉債稀釋區塊正下方；移除獨立 OWNERSHIP STRUCTURE 區塊；Lite／完整版皆可用。

## [v27.19] — 2026-10-24

### Fixed
- SGR KPI value boxes (#485): host `output:sgr_pct` on `column(6)` (not a bare lock wrapper) and scope `aspect-ratio: 1 / 1` on `.ynow-sgr-kpi-row` so terminal SGR and near-term session g stay square tiles.

### Notes
- en-US: Model Dashboard SGR row only. Other KPI grids keep their existing ratios.
- zh-TW：僅 Model Dashboard 的 SGR 數值框列；其他 KPI 網格維持原有比例。

## [v27.18] — 2026-10-24

### Fixed
- Investor MOS settings (#484): remove only the outer shinydashboard box border/shadow via scoped `ynow-mos-assump-panel`; keep title, contents, and inner `.ynow-mos-assump-block` borders.

### Notes
- en-US: MOS Assumptions tab outer frame only. Sibling sections and inner MOS blocks are unchanged.
- zh-TW：僅 MOS假設分頁「Investor MOS settings」外框；相鄰區塊與內層設定卡邊框不變。

## [v27.17] — 2026-10-24

### Changed
- Industry mcap-weighted upside treemap (#479): in-chart chain labels and upside % use per-cell Plotly `textfont$size` that grows with `|wavg_cagr|` (10–18px, clipped at `color_abs_max`), with `uniformtext` hide disabled so sizes are not flattened.

### Notes
- en-US: Larger absolute mcap-weighted annualized upside reads larger on the block chart; small or missing upside stays near the minimum size.
- zh-TW：產業市值加權年化估值漲幅絕對值越大，區塊圖標籤與數字字級越大；缺值或接近 0 維持較小字級。

## [v27.16] — 2026-10-24

### Fixed
- Sidebar rearrange (#480): in edit mode, top-level tab links set `draggable=false`, cancel `dragstart`, and use `-webkit-user-drag: none` so long-press drag reorders instead of pulling a native link ghost.

### Notes
- en-US: Enter Rearrange, long-press (~420ms), then drag vertically. Done still saves order. Outside edit mode, link behavior is unchanged.
- zh-TW: 點選「重新排列」後長按約 420ms 再垂直拖曳可重排；「完成」仍會儲存順序。非編輯模式的分頁連結行為不變。

## [v27.15] — 2026-10-24

### Fixed
- Post-login ACL (#477): push login-class access locks on the first post-chrome flush, before the points waterfall, so Asset Transmission with `unlock_type=login` unlocks with Decision Checklist timing.

### Notes
- en-US: Freemium ATX stays membership A. Points-class ACL still waits for FYN. Sticky/empty unlock_type rows stay locked until admin clears or re-saves.
- zh-TW: 資產傳導根系 freemium 仍為登入即解鎖（A）。點數解鎖 ACL 仍需 FYN；未填 unlock_type 的舊列仍維持鎖定，需管理員清除或重存。

## [v27.14] — 2026-10-24

### Changed
- Login → ready (#475): defer resume-token mint and durable last-ui prefs until after `ynow-authed` flush; keep `session_resume` validation on the critical path. Client `ynow_last_ui_v1` / restore_tab still drive first paint.

### Notes
- en-US: Interactive chrome appears after session validate; mint and server last-tab reconcile on the next flush. Points/ACL remain deferred.
- zh-TW: 互動 chrome 在工作階段驗證後即出現；mint 與伺服器上次分頁在下一輪 flush 補上。點數／ACL 仍延後。

## [v27.13] — 2026-10-24

### Changed
- Login → ready (#473): cache `ensure_schema` once per process; flush `ynow-authed` / last-tab before points and ACL; slim resume `ynow_points_on_login` when daily gifts exist; header banner skips full ledger; ACL evaluates unlock state in one batch.

### Notes
- en-US: Interactive chrome appears before points/ACL catch up; sessions, points integrity, ACL, and last-tab restore remain correct.
- zh-TW: 互動 chrome（`ynow-authed`）先出現，點數／ACL 隨後補上；工作階段、點數完整性、ACL、上次分頁還原仍正確。

## [v27.12] — 2026-10-24

### Changed
- Header right logo (#471): a second click while the logo is spinning accelerates the clockwise spin, cancels other tabs' in-flight Search/Lab work (discard gen / gen bump; no replacement scrape on non-ticker tabs), and focuses the current tab's soft refresh until that tab is idle.

### Notes
- en-US: Idle click still soft-refreshes only the current page with the slow spin. Further busy clicks reinforce accelerate + focus (latest wins). Macro/ATX keep existing inactive-tab stops.
- zh-TW: 閒置時點選右上小 logo 仍只重新整理目前分頁並慢速旋轉；旋轉中再點會加速旋轉、取消其他分頁載入／運算並專注目前分頁（最新一次點選為準）。Macro／資產傳導仍依既有「非作用中分頁」停止。

## [v27.11] — 2026-10-24

### Fixed
- Live shinyapps cold start (#469): MOS Assumptions tab called `ynow_member_gate_surface_ui(gate, body)` without `feature`, so `body` was missing and the worker exited with status 1. Now uses named `feature` / `gate` / `body` like Checklist. Hub test stub matches the live signature.

### Notes
- en-US: App boots again on shinyapps.io after the v27.10 MOS Assumptions ship; guest gate overlay for MOS Assumptions is unchanged.
- zh-TW: 修復 v27.10「MOS假設」上線後 shinyapps 無法啟動；訪客閘與 Checklist 相同，行為不變。

## [v27.10] — 2026-10-24

### Added
- **MOS Assumptions / MOS假設** tab (#467): investor-tunable Margin of Safety settings in one place — Bear/Base gate enables + floors, Value Alert default MOS %, HFV scenario bands, Quant Lab Mode A ladder cut-points and `bt_w_vg`.

### Changed
- Decision Checklist Bear/Base MOS controls move to MOS Assumptions (checklist shows a live mirror). Lab Fundamental `bt_w_vg` slider points to MOS Assumptions. HFV scenario thresholds and Mode A hysteresis cuts are session-overridable; validation engines stay on HFV / Quant Lab.

### Notes
- en-US: Fundamental MOS results stay on Smart Analysis / Checklist / reports; assumptions are adjustable on MOS Assumptions (Full guest-locked; Lite omits). HFV/Lab labels remain veto/diagnostic — not buy signals.
- zh-TW: 合理價算出的 MOS 結果仍在智慧分析／決策檢核／報告；可調假設集中在「MOS假設」（完整版訪客鎖；Lite 省略）。HFV／Lab 標籤仍為否決／診斷，非買進訊號。

## [v27.09] — 2026-10-24

### Changed
- System admin **Item locks** (#464): show an obvious read-only **Currently restricted / 目前已限制** list under the selected apply target (always-visible + Apply path). Multi-select users get per-user blocks; empty selection prompts to pick users (en-US + zh-TW) instead of a false “none”.

### Notes
- en-US: Restriction panel lists locked items for the current apply target; updates when scope or selected users change.
- zh-TW: 項目鎖定面板清楚列出所選套用對象下目前已限制項目；複選時依使用者分列；未選定使用者時提示先選取。

## [v27.08] — 2026-10-24

### Changed
- Admin **Items to restrict** fine catalog (#461): retire form `input:*` rows; add `output:*` numeric result targets (Composite / Smart Fair Value & MOS, DCF/DDM/RI/P/B/NAV/SOTP/rel KPIs, WACC, SGR %, estimated FCF). Kind label **Numeric result** / **數值結果**. Legacy `input:` store rows cleared on read (no remap). Lock/hide/maintenance wire via `data-ynow-lock`.

### Notes
- en-US: Restrict picker locks post-calculation figures, not form inputs or prose; multi-select Main menu includes outputs.
- zh-TW: 欲限制項目改鎖定試算後的數值結果（非表單輸入、非說明文字）；複選主選單含數值結果；舊 input 列讀取時清除。

## [v27.07] — 2026-10-24

### Changed
- System admin chrome (#460): unify Exit / Switch view / Self view / Guest / Omniscient into **one control-panel bar**. Drop the **Signed-in user mode** button (still the default on unlock). Remove the floating **Self view active** / 自身視角啟用中 toast; **Exit self view** lives on the bar. Omniscient keeps Guest-style background with warning-red text.

### Notes
- en-US: Cohesive control-panel strip; signed-in remains default self-view after unlock; no Self view active banner.
- zh-TW: 系統管理檢視改為單一控制列；解鎖後仍預設已登入使用者模式（不顯示該按鈕）；移除「自身視角啟用中」浮層提醒；結束自身視角在控制列上。

## [v27.06] — 2026-10-23

### Changed
- System admin: **Search users** on the **Users (de-identified)** title row (far right); filter via the **User id** column in place (no separate search-box row). **Items to restrict** is multi-select. System-admin unlock defaults to **Signed-in user mode** / 已登入使用者模式 (#458).

### Notes
- en-US: Title-row Search users focuses the User id filter; apply/remove ACL items support multi-select; default self-view after unlock is signed-in (not guest/omniscient).
- zh-TW: 「搜尋使用者」在標題列右側；以「使用者代號」欄位即時篩選；欲限制項目可複選；系統管理員解鎖後預設為已登入使用者模式。

## [v27.05] — 2026-10-23

### Changed
- US stock mode: entering a clear **4-digit** Taiwan listing code (e.g. `2330`, `0050`, or `2330.TW`) and pressing **Search** auto-switches to Taiwan stock mode (same `market_mode_pick` path) then runs the search (#452). Does **not** switch on typing alone.

### Notes
- en-US: Detection via `looks_like_tw_stock_code()`; wired only in `observeEvent(input$search)`; pending cross-market fetch after switch.
- zh-TW: 美股模式下輸入四碼台股代號後按 Search 才切換台股並搜尋；僅輸入不切換；沿用既有市場切換通知。

## [v27.04] — 2026-10-23

### Changed
- Fold Corporate AML into YNOW (#450): remove standalone **Corporate AML Signals** / 法人洗錢跡象 sidebar tab (`corp_aml`, Lite + Full). Keep `evaluate_corp_aml_signals` server-side; show **AML** marks on overlapping YNOW indicators (QoE / F-Score / statement alerts / Beneish / Schilit / risk matrix) when AML_C2/C3/C7 are alert/watch; alert-tier veto remains veto-only (never a buy signal).

### Notes
- en-US: AML badge + tooltip via `aml_mark_label` / `aml_mark_tooltip`; About copy references AML marks on YNOW (not a separate board).
- zh-TW: 法人洗錢跡象不再獨立側邊頁；YNOW 重疊指標旁標示 AML（僅否決／警訊）；About 改為「YNOW 上的 AML 重疊標示」。

## [v27.03] — 2026-10-23

### Changed
- System admin button chrome (#447): every **套用變更** / Apply changes control uses red background + white text; **全知模式** / Omniscient mode matches **訪客模式** / Guest mode background with warning-red text. Mode behavior unchanged.

### Notes
- en-US: Shared `.ynow-sysadmin-btn-apply` / `.ynow-sysadmin-btn-omniscient` classes (no purple/glow redesign).
- zh-TW: 系統管理「套用變更」改紅底白字；「全知模式」與「訪客模式」同底色、文字為警示紅；訪客／已登入／全知行為不變。

## [v27.02] — 2026-10-23

### Changed
- Snapshot tab: remove global **Ticker / Stock Code** and **industry info from Yahoo** chrome (#445). Parameter audit / restore surfaces unchanged; Lite keeps Manual adjustments + Current App Parameter Snapshot free.

### Notes
- en-US: Same clean `conditionalPanel` exclusion as Home / About / Macro / Blue Chip — not CSS hide. Locale keys remain for Company / model tabs.
- zh-TW: Snapshot 不再顯示「Ticker／股票代號」與「Yahoo 產業資訊」標題列；手改參數與目前 App 參數 Snapshot 維持 Lite 免費可用。

## [v27.01] — 2026-10-23

### Changed
- Ownership Structure Analysis deepen (#444): free-float–relevant top-10 when Yahoo institution/fund holders exist (TW may use labeled HTCDI ADR fallback); richer 法人 drill-down with name→public ticker map for top-5 + cross-hold when disclosed; honest empty otherwise.
- Also on this ship tree: Corporate AML Signals tab (#446) — statement-proxy signals, Lite-open.

### Notes
- en-US: Prefer Yahoo free-float holder lists over MOPS insider-only tables when available; institution click shows intro / top-5 / cross-holding only from disclosed sources (credibility labeled).
- zh-TW: 前十大優先顯示流通股相關（Yahoo 機構／基金；台股可標示對應 ADR）；點選法人時顯示簡介、前五大與交叉持股（僅在有揭露時），否則誠實留空。

## [v27.00] — 2026-10-23

### Changed
- Major live-line cut: folder **`app_26.0/` → `app_27.0/`**; display **v27.00** (`YNOW_VERSION_BUMP_MAJOR=1`).

### Notes
- en-US landmark (26.xx → 27): **Ownership Structure Analysis** / Company tab (Lite + Full) — ownership mix, recent buy/sell, historical volume, top-10 holders. Also: parallel tab-switch latest-wins loads (#436), Business Breakdown charts tinted from company logo brand colors (#437), social sign-in instant OAuth + Meta brand blue (#438).
- zh-TW landmark：公司分頁 **股權結構分析**（Lite／完整版皆可用）— 持股結構、近期買賣超、歷年成交量、前十大股東。同期間：分頁切換立即載入（#436）、業務拆解圖表依公司品牌色（#437）、社群登入即時導向＋Meta 品牌藍（#438）。

## [v26.64] — 2026-10-23

### Fixed
- Social sign-in: instant OAuth redirect; Meta / LinkedIn brand colors on sign-in controls (#438). Bundle `12729605`.

### Notes
- en-US: Remove artificial delay before social OAuth; Facebook/Meta button uses brand blue.
- zh-TW: 社群登入改為立即導向 OAuth；Meta／Facebook 按鈕採品牌藍。

## [v26.63] — 2026-10-23

### Added
- Business Breakdown charts use company logo brand colors when available (#437). Bundle `12729514`.

### Notes
- en-US: Segment / orders charts tint from logo palette; fallback to default chart colors.
- zh-TW: 業務拆解／訂單圖表優先套用公司 Logo 主色；無法取得時用預設色盤。

## [v26.62] — 2026-10-23

### Changed
- Tab switch: start selected page load without waiting on prior fetch (latest-wins) (#436). Bundle `12729485`.

### Notes
- en-US: Yield search / defer lazy mount / cancel stale Macro work so the new tab can start immediately.
- zh-TW: 切換分頁時立即開始載入新頁；舊頁請求可取消／丟棄過期結果。

## [v26.61] — 2026-10-23

### Changed
- Ownership Structure Analysis harden: TWSE STOCK_DAY volume fallback when Yahoo history is empty; TW structure adds official insider aggregate %; NDF/法人 detail intros without invented top-5; fast-tier ownership fetch cache.

### Notes
- en-US: Volume chart can show official TWSE 成交股數; foreign + disclosed-insider mix with residual labeled estimate. Bundle TBD on ship.
- zh-TW: 歷年成交量在 Yahoo 為空時改用證交所 STOCK_DAY；股權結構補內部人合計比例；國發基金等法人僅顯示官方簡介、不捏造前五大。

## [v26.60] — 2026-10-23

### Added
- Company tab **Ownership Structure Analysis / 股權結構分析** (Lite + Full): ownership mix KPIs, recent buy/sell flow, historical volume chart, top-10 holders with institution detail panel.

### Notes
- en-US: TW uses TWSE MI_QFIIS / T86 + MOPS t187ap11; US uses Yahoo quoteSummary. Cross-holding only when disclosed. Honest empty + credibility labels. Not in Lite omit set (outside Full-only FINANCIAL REPORT).
- zh-TW: 台股用證交所外資持股／三大法人買賣超與公開資訊觀測站內部人持股；美股用 Yahoo。交叉持股僅在有揭露時顯示。誠實留空並標可信度。

## [v26.59] — 2026-10-23

### Fixed
- Sidebar chip PCB traces: solid continuous strokes (not dashed); electric glow travels on a duplicate path layer (#429).

### Notes
- en-US: Base `.ynow-ckt-p` uses `stroke-dasharray: none`; traveling cyan glow stays on `.ynow-ckt-glow` with long-gap dashoffset. Bundle `12728797`.
- zh-TW: 側邊欄晶片線路改為實線（非虛線）；電光沿複製路徑行進，底層線路維持連續實線。

## [v26.58] — 2026-10-23

### Changed
- Plain-language rename for statement fill vs parameter auto-update UX (#428).

### Notes
- en-US: Mechanism A is **Fill from statements** (manual copy into module fields). Mechanism B is **Auto-update parameters when the ticker changes** (toggle on ticker load), with one-shot **Update parameters from current statements**. Dropped sync jargon for these paths only. Bundle `12728711`.
- zh-TW: 機制 A 統一為「從財報帶入」；機制 B 為「換股時自動更新參數」，單次為「依目前財報更新參數」。這兩條路徑不再用「同步」口吻。Bundle `12728711`。

## [v26.57] — 2026-10-23

### Fixed
- Macro + Model Dashboard: restore visible Value Alert bells on KPI / valueBox surfaces (#424).

### Notes
- en-US: Macro bells were black-on-dark ink; Model Dashboard bells painted under AdminLTE `.small-box` / `.info-box`. Fix appends the bell after wrapped UI, lightens Macro marks, and keeps guest dim readable. Bundle `12728655`.
- zh-TW: Macro KPI 鈴鐺改為淺色半透明；Model Dashboard 將鈴鐺畫在 valueBox／infoBox 之上，避免被 AdminLTE 蓋住。Guest 淡化仍可辨識。Bundle `12728655`。

## [v26.56] — 2026-10-23

### Fixed
- Settings (signed-in): restore **主色系 / Color theme** personalization picker (logo / mono / ocean / forest) on the Settings title row (#423).

### Notes
- en-US: Settings reused Account `ynow-maint-shell` chrome but omitted `ynow_maint_theme_select_ui()`; Account overview and Points ledger still had the control. Persistence unchanged (`localStorage` `ynow_maint_theme`). Bundle `12728551`.
- zh-TW: 登入後「設定」補回與帳號維護頁相同的主色系選項（Logo 藍綠／黑白／藍海／森林）；仍以本機 `localStorage` 套用至維護殼層。Bundle `12728551`。

## [v26.55] — 2026-10-23

### Fixed
- Sidebar circuit: clamp vertical extent so fade-to-black starts by the YNow brand logo; electric blue stroke travel/glow (not image scaleY scroll) (#422).
- Header wordmark: solid black title strip on collapsed-sidebar scroll; no AdminLTE white flash; no vein/pattern through the wordmark (#422).

### Notes
- en-US: Circuit overlay is bottom-anchored (`min(42vh, 380px)`); SVG stroke-dash travel + glow pulse. Title strip stays `#000` when the sidebar is collapsed and the page scrolls. Bundle `12728418`.
- zh-TW: 側邊欄線路最長到 YNow logo 即 fade 至全黑；動態為線路電光（非整圖上下移動）。收合側欄捲動時「The YNow App」標題區維持黑底、無圖樣透出。Bundle `12728418`。

## [v26.54] — 2026-10-22

### Added
- TW Business Breakdown: FinmoConf → latest MOPS 法說會 presentation PDF (zh preferred) as automatable Estimate source for status-only 訂單／供應鏈／今後發展 (#421).

### Notes
- en-US: FinmoConf company HTML only (no `/api/`); amounts only when stated; merges with Fugle; SA last-resort; AlphaMemo human outbound. Bundle `12726282`.
- zh-TW: FinmoConf 公司頁發現最新簡報 PDF（不呼叫 `/api/`）；狀態摘錄＋明列金額；與 Fugle 合併。Bundle `12726282`。

## [v26.53] — 2026-10-22

### Fixed
- Sidebar chip: longer SVG PCB circuit traces (natural-size foot PNG, no stretch) with logo blue↔white strokes and upward fade (#418).

## [v26.52] — 2026-10-22

### Fixed
- shinyapps.io start crash (`exit status 1`): unescaped `"` in `ynowMacroOpenIndex` `querySelector` inside `tags$script(HTML("…"))` broke R parse of `ynow_ui.R` (v26.51 / #419).

### Notes
- en-US: Live tip restored — parse + Listening; no formula changes.
- zh-TW: 修復線上啟動失敗（R 剖析錯誤）；無評價公式變更。

## [v26.47] — 2026-10-22

### Fixed
- Business Breakdown（業務拆解）empty sections collapse: Section IV analysis groups (`orders` / `customers` / `suppliers` / `markets` / `context`) and tall plotly shells no longer leave blank bordered panels when packs are ineligible or honest-empty.
- Chapter III revenue-mix donut mounts only when slices exist; BCG collapses when not eligible. Chapters V–VI and shared chrome hide when empty.

### Notes
- en-US: Empty groups collapse — never estimated; Start analysis toolbar stays. No new valuation formulas.
- zh-TW: 無資料的業務拆解區塊改為收合，不再留下空白面板；絕不推估。開始分析工具列仍保留。

## [v26.46] — 2026-10-22

### en-US
- **業務拆解 / order research:** TW preferred automatable path is now Fugle 法說會備忘錄 HTML (`estimate`). Fact extractors read stated backlog / CapEx / customer share in zh-TW when present. AlphaMemo free transcripts stay human-outbound only (no HTML/API scrape). Seeking Alpha HTML remains last-resort.
- **US free SEC path:** `.ynow_us_ec_from_sec_8k` now reads Python `short_names` / `excerpts` / `full_texts` so Item 2.02-style 8-K text can reach extractors without a paid transcript API key.

### zh-TW
- **業務拆解／訂單研究：** 台股可自動化偏好路徑改為富果直送法說會備忘錄 HTML（估計）。來源文字若明列在手訂單、資本支出、客戶營收占比，才寫入事實。AlphaMemo 公開逐字稿仍僅人工外連（不擷取 HTML／API）。Seeking Alpha HTML 維持最後備援。
- **美股免費 SEC 路徑：** 修正 8-K 附註平行欄位對應，使 Item 2.02 類內文可進入分析，無需付費逐字稿 API key。

## [v26.45] — 2026-10-22

### Changed
- Business Breakdown **Company orders & market concentration**: same analysis types are grouped together (order quantity → major-customer revenue mix → major suppliers → major markets → sources/cross-check context) instead of a scattered three-column filing grid plus a separate Order research block.
- Filing concentration charts sit with the matching disclosed order facts; empty when undisclosed.

### Notes
- en-US: Consolidated UX only — no new valuation formulas; Start analysis still gates disclosed order facts.
- zh-TW: 業務拆解「公司訂單與市場集中度」將相同分析整併同組（訂單數量／重大客戶營收貢獻／主要供應商／主要市場／來源與交叉驗證）；財報集中度與已揭露訂單事實並陳，未揭露留白。

## [v26.42] — 2026-10-22

### Fixed
- Header wordmark strip (`.logo` / `.ynow-app-title`) is **transparent** again so it blends with the black banner.
- Branch veins stay clear of the title text via a horizontal leaves mask (far-left gutter + after ~252px hole under the wordmark), including on hover.
- Trailing version digit remains unclipped (`overflow:visible` + shrink-wrap).

### Notes
- en-US: Single gold title on a transparent brand strip; organic veins decorate beside the wordmark, not through it.
- zh-TW: 標題列字樣底透明融入黑底橫幅；枝狀 veins 不穿過標題文字（含懸停）；版本號末位數字完整可見。

## [v26.40] — 2026-10-22

### Fixed
- Sidebar **Rearrange / 重新排列**: locale switch now updates the button (boot slim map keeps `sidebar_reorder_*`; boot merge no longer wipes full strings).
- Sidebar tab reorder after login: Shiny 1.14 arity-0 page-pin stub no longer aborts the reorder IIFE; `menuRoot()` targets `ul.sidebar-menu` (not the empty `#sidebar_tabs` DIV).

### Notes
- en-US: After sign-in, Rearrange enters edit mode (Done to save); long-press-drag reorders top-level tabs; order persists.
- zh-TW: 登入後按「重新排列」進入編輯（「完成」儲存）；長按拖移調整側邊欄分頁順序並持久化。

## [v26.39] — 2026-10-22

### Fixed
- Sidebar chip: blue circuit is **line strokes only** on black (de-backgrounded PNG); bottom-up glow **fades out upward** into the sidebar.
- Header wordmark hover: no branch/vein flash (`.logo` stays above foliage with opaque black).
- Header wordmark: trailing version digit no longer clipped (e.g. `8` in v26.38 / v26.39).

### Notes
- en-US: Circuit traces dissolve upward on the black sidebar chip; title stays plain black on hover with the full version string visible.
- zh-TW: 側邊欄晶片藍線路僅保留線條並向上淡出融入黑底；標題列懸停不閃枝狀背景；版本號末位數字完整可見。

## [v26.38] — 2026-10-22

### Fixed
- Header wordmark: only one 「The YNow App v…」 — removed #404 pill padding that offset the load-bar base/fill into a ghost duplicate; hide the base track when load is complete.
- Branch veins no longer paint the title block background — restore opaque black `.logo` brand strip; veins remain visible beside the strip (navbar side) only.

### Notes
- en-US: Single gold title on plain black brand chrome; organic vein strokes stay clear of the wordmark box.
- zh-TW: 標題列只保留一個「The YNow App v…」；枝狀 veins 不進入標題區塊黑底，僅在標題旁裝飾。

## [v26.37] — 2026-10-22

### Changed
- Chrome glow: line-stroke-only organic veins flush to the far-left of the black top banner; 「The YNow App」 on an opaque black wordmark pill (no fill under the text).
- Sidebar foot chip: black background with logo-blue circuit line traces only (no teal wash).

### Notes
- en-US / zh-TW: no new user-facing copy.

## [v26.36] — 2026-10-22

### Added
- Chrome atmosphere (A+B): organic-branch veins on black top banner left (logo-green glow) and circuit-trace sidebar foot chip (logo-blue glow).

### Notes
- en-US / zh-TW: no new user-facing copy.
- Follow-up: line-stroke-only veins (no filled color wash); header veins outside title text box.

# Changelog

All notable **display-version** ships of the live line (`app_28.0/`; formerly `app_27.0/` through v28.51) are recorded here.

Format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
Section headers are en-US; prose uses **American English** and **Taiwan Traditional Chinese** (台灣投資界用語) where helpful. Formal finance terms stay in English (WACC, FCFF, MOS, …).

**Canonical live baseline:** `scripts/DEPLOY_BASELINE.txt` (`display_version`, `bundleId`, commit).  
**GitHub Releases:** https://github.com/lawrencekuo1118/theYNowApp/releases  
After each deploy, prefer a Release tag matching `display_version` (see `scripts/record_github_release.sh`).

Older folder trees (`app_8.0`…`app_24.0`) were removed from git (C-DEAD-05); recover from history or prior Releases. This file backfills recent ships that can be evidenced from git log / baseline — it does **not** invent unshipped history.

## [Unreleased]

### Changed

- CI/CD: live-line GitHub Actions (`Live-line CI`) run offline valuation + Phase 1 checks on `app_27.0/**`, `scripts/**`, and workflow paths (no vacuous skip for app PRs).
- Docs: root README ship/CI/Release pointers; `scripts/record_github_release.sh` for soft-fail Release publish after deploy.

## [v26.35] — 2026-10-22

### Added

- **Count / countdown badges** (PR #402): count-gated controls append `(remaining)/(total)` after the label (Download Report PDF freemium daily free quota; Class C ACL `free_count`). Time-limited Class C windows and active maintenance show a live mini countdown on a secondary/reserved line so the primary label is not covered or squeezed.
- Server-authoritative badges via `ynow_access_quota_badges` + PDF quota push; client tick; refresh after use / expiry.
- zh-TW：次數限制控件標籤後顯示「(剩餘／總次數)」；限時條件與維護視窗以迷你倒數顯示剩餘時間（勿遮住原標籤）。
- Live baseline bundle **12724087** / display **v26.35**.

## [v26.34] — 2026-10-22

### Changed

- **About Data sources** (PR #401): remove the long sidebar「資料來源／Data Source」blurb; add a dedicated About section **資料來源 / Data sources** (en-US + zh-TW via `ui_locale.R`) covering Yahoo/yfinance, Rf (^TNX / TPEx), TWSE·TPEx·MOPS, SEC EDGAR, and how Fair Value / screens use those feeds.
- zh-TW：側邊欄不再顯示長「資料來源」說明；改在關於分頁集中陳述現況來源與估值用法（台灣投資界用語）。
- Live baseline bundle **12724056** / display **v26.34**.

## [v26.33] — 2026-10-22

### Changed

- **Sidebar Rearrange label** (PR #400): after login, the date-row tab-order control reads **Rearrange** (en-US) / **重新排列** (zh-TW) instead of Customize / 自訂設定. Title + guest toast aligned.
- zh-TW：登入後側邊欄日期列「重新排列」；勿用陸系「自定义／自訂設定」行銷口吻。
- Live baseline bundle **12724005** / display **v26.33**.

## [v26.32] — 2026-10-22

### Added

- **System admin Audit log / 操作紀錄** (PR #399): Sys. Admin pill tab records every ops mutation (Item locks apply/remove, maintenance set/clear, view-as / self-view, points adjust, portal enter/exit). Newest first; append-only (no clear/delete UI); each row retained at most **24 hours** (server clock) then auto-purged. Supabase Postgres `ynow_admin_ops_audit` with file fallback; fail closed.
- zh-TW：系統管理「操作紀錄」分頁；累積列表（由新到舊）、介面不提供清除／刪除、逾 24 小時自動清除。
- Live baseline bundle **12723993** / display **v26.32**.

## [v26.31] — 2026-10-22

### Added

- **Banner right logo tab refresh** (PR #398): black top-banner right small logo click soft-refreshes the **current sidebar tab** only (lazy-host remount + optional ticker re-search; no full session reload). While that tab is loading/refreshing, the logo **slowly rotates clockwise** and stops when idle.
- zh-TW：黑色頂欄右側小 logo 點選後只重新整理**目前分頁**；載入／重新整理期間 logo 順時針慢轉，完成後停止。Title／aria：**Refresh current page**／**重新整理目前分頁**。
- Live baseline bundle **12723970** / display **v26.31**.

## [v26.30] — 2026-10-22

### Added

- **Maintenance item catalog completeness** (PR #397): Sys. Admin Maintenance **項目** lists the full shared product/service catalog with Item locks (~99 ids — tabs through fine numeric inputs / sections / reports). Entries with a configured window show **Expected:** / **預計時間:** start–end in the menu (active or scheduled).
- zh-TW：維護「項目」選單補齊產品／服務目錄；已設定時段者顯示「預計時間: 開始-結束」。
- Live baseline bundle **12723900** / display **v26.30**.

## [v26.29] — 2026-10-22

### Added

- **System admin self view modes** (PR #396): next to Switch view — **Guest mode**, **Signed-in user mode** (all-user ACL only), **Omniscient mode** (lift all locks/hides; header title warning red `#DC3545`). Quick apply / 快速套用 (en-US + zh-TW).
- zh-TW：系統管理自身視角（訪客／已登入／全知）；全知模式標題為警示紅。
- Live baseline bundle **12723867** / display **v26.29**.

## [v26.28] — 2026-10-22

### Changed

- **Account guest-hidden (no demo / no Sign-in promo)** (PR #395): `account` joins non-product hide-vs-show surfaces — removed `www/demos/account.*`, generator target, and Account 推廣登入文案 / promo page (guest path is css_hide only).
- zh-TW：帳號工作區對訪客為隱藏／顯示（不鎖、不做推廣登入頁），不再附示範影片。
- Live baseline bundle **12723808** / display **v26.28**.

## [v26.27] — 2026-10-22

### Changed

- **Gate demos product-only** (PR #394): Sign-in teasers ship only for product surfaces (`lab`, `checklist`, `alerts`, `account`, `pdf`, `atx`). Non-product / service ids (`snap_defaults`, `inner_lock`) are hide-vs-show only in product policy — no demo assets (and not Sign-in-promo targets); removed their `www/demos` files and generator targets.
- zh-TW：示範短片僅產品頁／功能；非產品服務項原則上只分隱藏與否、不鎖也不做推廣登入頁，故不再附示範影片。
- Live baseline bundle **12723771** / display **v26.27**.

## [v26.26] — 2026-10-22

### Changed

- **Gate demo videos from live App UI** (PR #393): Sign-in-required teasers under `www/demos/<feature>.{mp4,webm}` are ~10s Playwright scrolls of the running App (real chrome / tabs), not fixture HTML. Regenerate with `bash scripts/record_gate_demos.sh` (local Shiny + `YNOW_DEMO_CAPTURE=1`; never on shinyapps). Deleted `scripts/gate_demo_pages/`.
- zh-TW：需登入閘的示範影片改為本機實際 App 畫面錄製（約 10 秒），不再用假 HTML 頁；以 `record_gate_demos.sh` 重錄。
- Live baseline bundle **12723730** / display **v26.26**.

## [v26.25] — 2026-10-22

### Added

- **System admin Maintenance / 維護** (PR #390): time-windowed page/tab/element outage for **all users**; copy「維護中」+ newline「預計時間: start-end」(en-US: Under maintenance / Expected: …). Content unusable like a lock, but sidebar/menu is **non-clickable** (unlike Item locks / guest_menu_lock). When the configured **end** time is reached, restrictions **auto-lift** on the server clock (no admin click). Persist in Supabase `ynow_maintenance` (fail-closed); distinct from Checklist gate overlay.
- zh-TW：系統管理「維護」可對目錄項目設定時段；進行中顯示「維護中／預計時間」且選單不可點；結束時間到自動恢復。

### Changed

- Home Sign-in · Register · About on one row (PR #389) landed in this tip with #390/#391.
- **Black top-banner Sign in: no white outer border** (PR #392): remove border/outline/box-shadow on header auth controls; keep black banner, white label, and hover wash. Single-entry viewport rule unchanged (≤767 date-row text links; ≥768 banner).
- zh-TW：頂部黑列登入控制項去掉白框／外框，僅保留文字與 hover；窄／寬單一登入入口規則不變。
- Live baseline bundle **12723615** recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.24] — 2026-10-22

### Changed

- **Sign-in gate overlay shell** (PR #391): guest `guest_menu_lock` and ACL whole-tab locks share the Checklist-style surface overlay (white-fade + **Sign in required** / **需登入帳號**). Decision Checklist keeps unlock + SOP demo **1:1 side-by-side**; Lab, Value Alerts, and Asset Transmission Root use the stacked shell; ACL `effect=lock` tabs use the same overlay. Lite omit set unchanged.
- zh-TW：訪客選單鎖與 ACL 整頁鎖定共用決策檢核式覆層（淡白底＋需登入帳號）；決策檢核維持解鎖區與 SOP 示範並排；Lab／警報／資產傳導根系為堆疊殼層。
- Live baseline bundle **12723569** recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.23] — 2026-10-22

### Fixed

- **Single sign-in entry by viewport** (PR #388): at the **768px** breakpoint, only one auth chrome surface is visible. Narrow (`max-width: 767`): Sign in / Sign out as text links beside the sidebar date (12px). Wider (`min-width: 768`): black top-banner Sign in button; date-row auth hidden. Never both.
- zh-TW：窄螢幕僅側欄日期旁登入文字連結；寬螢幕僅頂部黑列按鈕；兩處不同時顯示。
- Root cause: later header `display:flex !important` beat mobile hide; date-row `display:none` lost to shared `.ynow-auth-links { inline-flex }` on desktop.
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.22] — 2026-10-22

### Changed

- **Decision Checklist Sign-in gate** (PR #387): Unlock Decision Checklist / 解鎖決策檢核 sits **1:1 side-by-side** with Decision Checklist demo — Decision SOP flow / 決策檢核示範——Decision SOP 流程. Locked page fades to white under a surface **Sign in required** / **需登入帳號** overlay (HFV Section B/W; logo blue–green–white CTAs). Lab/alerts stay stacked; Lite omit unchanged.
- zh-TW：決策檢核訪客閘門改為解鎖區塊與 SOP 示範並排 1:1，鎖定頁面淡白為底、需登入帳號覆層覆蓋（非遠處空盒）。
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.21] — 2026-10-22

### Added

- **Business Breakdown Reconciliation / 對帳 — commercial copy** (PR #386): investment-desk labels (Filed consolidated / Sum of businesses / Unassigned gap), match-vs-gap verdict, per-line gap notes with share of filed; en-US + zh-TW.
- zh-TW：對帳改為「合併財報已申報／各事業加總／尚未歸屬差額／差額佔比」，並以「對得上／尚有差額」結論說明數字怎麼讀。
- Also ships tip with **earnings-call source stack** from PR #385 (AlphaMemo TW outbound + Statementdog US; Seeking Alpha HTML last-resort) when deploying this tip.

### Changed

- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.19] — 2026-10-21

### Added

- **Account points top-up / 點數儲值** (live ship of PR #381): Redeem-code path on Account overview credits FYN or PYN via the existing points ledger (no payment processor). Shows FYN/PYN rules; en-US + zh-TW. Optional `YNOW_POINTS_REDEEM_SEED` for ops codes. Admin grant path unchanged.
- zh-TW：帳號總覽可兌換儲值碼入帳 FYN／PYN；無刷卡結帳；每帳戶每碼一次；可至點數流水確認。
- Does not regress mobile login/points, single-device session, or US earnings-call ingest.
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.18] — 2026-10-21

### Added

- **US earnings-call ingest / 美股法說會擷取** (live ship of PR #380): BBLab order-research path for US tickers — licensed transcript API (env keys only) → SEC 8-K body → company IR link-out. Seeking Alpha is human outbound only (no SA HTML scrape). Honest empty when undisclosed; TW leave-as-is. Attaches `order_disclosures$earnings_call` + UI block (en-US + zh-TW).
- zh-TW：美股 BBLab 訂單研究可走法說／8-K 擷取路徑；Seeking Alpha 僅人工外連；未揭露時誠實空白；台股路徑不變。
- Does not regress mobile login/points or single-device session (redeployed from current master tip).
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.17] — 2026-10-21

### Added

- **Single-device session / 單一裝置登入** (live ship of PR #379): One active resume token per user. New sign-in soft-revokes other `ynow_auth_sessions` rows in the same mint transaction. Open tabs poll and clear local chrome when taken over (without wiping the newer token). Same-browser peer tabs get a `storage` hint. en-US + zh-TW kick copy.
- zh-TW：每位使用者僅保留一組有效恢復權杖；其他裝置／分頁登入會撤銷舊權杖，並以通知告知本裝置已登出。明確「登出」與變更密碼仍結束工作階段；30 天恢復機制保留。
- Does not regress mobile login/points (redeployed tip from current master).
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.16] — 2026-10-21

### Changed

- Mobile login/points tip redeploy to live (bundle `12721592`). Display version bump to v26.16. Single-device session was merged in git (#379) ahead of this tip; live HTML verification for that Feature completed on the following ship.
- zh-TW：行動版登入／點數線上 redeploy；單一裝置登入功能於下一版確認上線。

## [v26.15] — 2026-10-21

### Changed

- **Home load / 首屏效能**: Defer MathJax off the Home critical path — Basic Setup methodology no longer calls `withMathJax()` (which hoisted a blocking CDN script into `<head>`). MathJax loads async on demand for get_started / HFV / Lab. Gate demo videos use `preload=none` without autoplay and play only when visible (PR #378).
- zh-TW：首頁不再為 MathJax CDN 阻塞；評價方法論改為需要時才載入。會員閘示範影片不自動預抓，進入可視區才播放。
- Before (v26.14): HTML ~1,154,586 bytes; MathJax in document; 6× autoplay. After: MathJax off eager methodology path; 0 autoplay.
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.14] — 2026-10-21

### Fixed

- **Lock first-paint / 鎖定首屏**: Full-mode guest locks (sidebar lock icon + light gray, member gates, Download Report) paint locked in the initial HTML. `ynow-auth-feature` is stamped on `<body>` when account login is enabled, so chrome no longer flashes unlocked while waiting for the Shiny `ynowAuthFeature` websocket message (PR #377).
- zh-TW：完整版訪客鎖定（側邊欄鎖圖示＋淺灰、會員閘、下載報告）在首屏 HTML 即顯示鎖定；登入後點數／ACL 仍鎖定項目維持鎖住樣式，不會被藏起。
- Live baseline bundle recorded in `scripts/DEPLOY_BASELINE.txt` after deploy.

## [v26.13] — 2026-10-21

### Changed

- **Last UI / 上次畫面**: After sign-in or resume, restore last ticker with the last sidebar tab for signed-in members; uid prefs path (PR #376).
- zh-TW：登入或恢復後一併還原上次 ticker 與側邊欄分頁。
- Live baseline bundle `12720900` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.12] — 2026-10-21

### Changed

- **Sign in required / 需登入帳號**: Member and Account gates use the same Section block chrome as Historical Fundamental Validation (`ynow-hfv-chapter`): white B/W panel, kicker + title head. CTAs use logo blue (Sign in) and green outline on white (Register) (PR #374).
- zh-TW：需登入閘改套 HFV 分頁 Section 區塊樣式（黑白面板）；按鈕為 logo 藍／綠／白。
- **Account / 帳戶**: After sign-in or browser resume, restore the member’s last sidebar tab and ticker (`last_ui_surface`); Sign out keeps prefs and only revokes the resume token. Sys. Admin is never restored for members (PR #375).
- zh-TW：登入或瀏覽器恢復後回到上次側邊欄分頁與 ticker；登出只撤銷恢復權杖、保留偏好。一般會員不會被帶回系統管理頁。
- Live baseline bundle `12720734` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.11] — 2026-10-21

### Added

- **Account / 帳戶**: Signed-in members stay signed in after closing the browser or tab. A durable resume token (default 30 days) restores the session on the next visit. Sign out and password change revoke it (PR #372).
- zh-TW：登入後關閉瀏覽器或分頁不會強制登出；下次開啟會自動恢復（預設 30 天）。只有「登出」或變更密碼才會撤銷。
- Live baseline bundle `12720607` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.10] — 2026-10-21

### Fixed

- **Company / 公司**: Last Price, Market Cap, and EPS (TTM) strip uses the same content column width as Company Overview (`--ynow-page-max`, 1200px centered) (PR #371).
- zh-TW：最新股價、Market Cap、EPS (TTM) 指標列寬度與「公司概況」區塊對齊。
- Live baseline bundle `12720553` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.09] — 2026-10-21

### Changed

- **Business Breakdown / 業務拆解**: Order research adds a Taiwan-first source stack (MOPS → company IR → statement cross-check). Each fact shows credibility. Broker and industry sources are estimate-only and cannot fill Backlog or Bookings. Statement proxies (合約負債／RPO／合約資產／存貨／應收帳款／營業現金流) stay cross-checks, not invented Backlog (PR #370).
- zh-TW：訂單研究新增台灣來源優先序（公開資訊觀測站 → 公司 IR → 財報交叉驗證）與可信度標示。券商與產業來源僅供估計，不填入 Backlog／Bookings。財報間接科目只做交叉驗證，不當成在手訂單。
- Live baseline bundle `12720374` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.08] — 2026-10-21

### Changed

- **Business Breakdown / 業務拆解**: Order research now leads with three disclosed facts — order quantity, major suppliers, and major-customer revenue mix. Earnings-call figures are labeled separately from filings. Quality, conversion, cash, and valuation stay in a collapsed secondary section (PR #369).
- zh-TW：訂單研究改以訂單數量、主要供應商、重大客戶營收貢獻為主。法說會數字與財報分開標示來源。其餘層收在次要區。
- Live baseline bundle `12720232` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.07] — 2026-10-21

### Added

- **Business Breakdown / 業務拆解**: Order research panel after concentration charts shows current disclosed status only (scale, quality, conversion, profitability, statement cash items, backlog coverage). KPI cards include Book-to-Bill and backlog coverage, plus an industry lens. Start analysis builds one `OrderResearchPack` for the current ticker. Missing backlog or bookings stays empty. No Bear/Base/Bull table, no EPS/FCFF extrapolation, and no assumed conversion rate (PR #368).
- zh-TW：業務拆解在集中度圖之後新增訂單研究，只顯示已揭露現況（Book-to-Bill、訂單營收覆蓋率、產業透鏡）。未揭露的 Backlog／Bookings 留白。不做 Bear／Base／Bull、EPS／FCFF 外推或假設轉換率。
- Live baseline bundle `12720126` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.06] — 2026-10-21

### Changed

- **Mobile only:** Sign in / Sign out restored beside the sidebar date as **text links** matching the date font size (12px); not buttons. Desktop keeps the header Sign-in control (PR #367).
- zh-TW：僅手機版將登入／登出改回側邊欄日期旁的文字連結（字級與日期一致）；桌面版維持頁首 Sign in。
- Live baseline bundle `12720021` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.05] — 2026-10-21

### Added

- **Business Breakdown / 業務拆解**: TW major customers / suppliers / markets now ingest from **MOPS shareholder annual reports** (Art. 18 附表十六; official `doc.twse.com.tw` PDFs via `pypdf`). US path remains SEC EDGAR concentration notes. Honest empty when undisclosed — no marketing scrapes (PR #366).
- zh-TW：台股主要客戶／供應商／地區別改由公開資訊觀測站股東會年報穩定來源擷取；查無揭露時維持誠實空狀態。

### Changed

- Live baseline bundle `12719937` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.04] — 2026-10-21

### Added

- **Business Breakdown / 業務拆解**: **Company orders & market concentration** block — major markets (filed geography / customer location), major customers, and major suppliers, charted with native plotly (PR #365).
- Prefer SEC 10-K segment / concentration footnotes via existing slow statement cache; honest empty states when undisclosed; TW major-customer/supplier parsers marked pending (no marketing-page estimates).
- zh-TW：業務拆解新增「公司訂單與市場集中度」— 主要市場分布、主要客戶、主要供應商來源；優先財報／附註，查無揭露時誠實空狀態、不推估。

### Changed

- Live baseline bundle `12719767` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.03] — 2026-10-21

### Added

- **Forgot password / 忘記密碼**: login modal requests Supabase Auth recovery email (`POST /auth/v1/recover`); anti-enumeration success copy; recovery return (`type=recovery`) opens set-new-password panel; syncs `ynow_users.password_hash` after `PUT /auth/v1/user` (PR #364).
- Signed-in Account overview **Change password / 變更密碼** (social-only accounts may set a first password without a current password).
- zh-TW：登入視窗可申請密碼重設信；重設連結返回後設定新密碼；帳號總覽可變更 Email 登入密碼。

### Changed

- Live baseline bundle `12719321` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.02] — 2026-10-21

### Added

- Settings **Gain / loss colors**（漲跌底色）: choose follow-market, green/red, red/green, blue/red, or red/blue; persisted in `user_settings` and applied via `--ynow-chg-*` / `data-ynow-gain-scheme` (Macro, HFV, ATX move colors, Blue Chip treemap) (PR #363).
- Account overview **Points top-up**（點數儲值）placeholder: title, short copy, disabled Coming soon CTA — no payment flow.
- zh-TW：設定可選漲跌底色（跟隨市場／綠紅／紅綠／藍紅／紅藍對調）；帳號總覽預留點數儲值區塊（即將開放，不會收費）。

### Changed

- Live baseline bundle `12719276` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.01] — 2026-10-21

### Added

- Sysadmin **Item locks**: configure **unlock condition** per locked item — **Unlock after login** / **Points unlock** (FYN amount) / **Conditional unlock** (free uses and/or time-limited window). Default scope = all users; selected-user overrides allowed (PR #362).
- Persist unlock rules + runtime unlock state in Supabase Postgres (`ynow_access_locks` / `ynow_access_unlock_state`) with fail-closed RLS; file fallback for offline tests.
- 「目前限制」 status lines include the unlock rule (en-US + zh-TW).
- zh-TW：系統管理員項目鎖定可設定解鎖條件（登入即解鎖／點數解鎖／條件解鎖的免費次數或限時）；預設套用所有使用者，亦可覆寫選定使用者。

### Changed

- Admin ACL formal classes: **A login** / **B points** / **C conditional** (membership freemium catalog remains A/B only).
- Live baseline bundle `12719128` (`scripts/DEPLOY_BASELINE.txt`).

## [v26.00] — 2026-10-21

### Added

- Signed-in **Settings** sidebar tab (below About, above Account) with durable prefs: **quick-hide locked items**, preferred language, preferred market on sign-in, compact sidebar spacing (`ynow_user_prefs` key `user_settings`) (PR #360).
- White separator line under About before Settings / Account when signed in.
- en-US / zh-TW: `menu_settings`, `settings_*` (zh-TW：**快速隱藏鎖住項目**; avoid Mainland「一鍵」).
- zh-TW：登入後關於下方白線區隔帳號區；新增設定分頁，可快速隱藏仍鎖住的側邊欄項目並持久化。

### Changed

- Major live-line cut: folder **`app_25.0/` → `app_26.0/`**; display **v26.00** (`YNOW_VERSION_BUMP_MAJOR=1`).
- Live baseline bundle `12719094` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.96] — 2026-10-21## [v25.97] — 2026-10-21

### Fixed

- Sysadmin Item locks: when **Apply to / 套用對象** is **Selected user / 選定使用者**, **Currently restricted / 目前限制** live-updates from the chosen **Select user id / 選擇使用者代號** (not stale first-row / not global-only) (PR #361).
- zh-TW：套用對象為選定使用者時，「目前限制」隨選擇使用者代號即時更新。
- Live baseline recorded in `scripts/DEPLOY_BASELINE.txt` after ship.

## [v25.96] — 2026-10-21

### Changed

- Sidebar **stock pins** from Recent Search: long-press tickers into a **4×3** grid (max **12**); refuse a 13th with toast; signed-in persistence via `pinned_recent_search` (PR #357).
- Remove page-pin tray/CSS/locale so tab long-press stays **customize + drag reorder** only (#359).
- en-US / zh-TW: `recent_search_max_toast`.
- zh-TW：最近搜尋長按釘選股票，最多 12 檔（4×3）；側邊欄分頁長按留給自訂排序。
- Live baseline bundle `12718955` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.95] — 2026-10-21

### Added

- Download Report UI: live remaining free PDF downloads (Asia/Taipei day) plus FYN points rules near the sidebar button; Snapshot CSV shows free-after-sign-in / Lite-free hints (no points gate on Lite) (PR #358).
- zh-TW：下載報告旁顯示今日剩餘免費次數與點數規則；Snapshot 下載標明登入後免費；Lite 維持完全免費。
- Signed-in sidebar tab reorder: **Customize / 自訂設定** on the date row enables long-press-drag of top-level menu items; **Done / 完成** persists order via `ynow_user_prefs` key `sidebar_tab_order` (PR #359).
- en-US / zh-TW: `sidebar_reorder_*` locale keys.
- zh-TW：登入後可自訂側邊欄分頁上下順序（先按自訂設定，長按拖移，再按完成儲存）。

### Changed

- Disabled mistaken page-pin long-press UX from v25.93 so menu long-press is edit-mode reorder only; stock recent-search chip pins unchanged. Prefs API for `pinned_sidebar_tabs` retained.
- Live baseline bundle `12718935` (`scripts/DEPLOY_BASELINE.txt`) — supersedes interim #359-only bundle `12718919` after #358 merge deploy.

## [v25.94] — 2026-10-21

### Added

- Signed-in search history: persist ticker/company lookups for the last 24 hours via `ynow_user_prefs` key `recent_search_history_24h` (additive; does not share `pinned_recent_search` / stock-pin grid keys); reload into Recent Search chips + empty typeahead on login. Guests stay in-session only (PR #356).
- en-US / zh-TW: `recent_search_24h_hint`, `recent_search_24h_empty`.
- zh-TW：登入後記住近 24 小時搜尋紀錄；超過則自動清除。與釘選代號／頁面釘選分鍵儲存。

### Changed

- Live baseline bundle `12718890` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.93] — 2026-10-21

### Added

- Sidebar page pins: up to 12 tabs in a 3-column tray; persist after login (PR #355).
- zh-TW：側邊欄頁面釘選（最多 12、三欄）；登入後跨工作階段保留。

### Changed

- Live baseline bundle `12718845` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.92] — 2026-10-21

### Fixed

- Sign-in gate demos (`www/demos/<feature>.{mp4,webm}`): ~10s teasers now scroll tab-style UI (KPI / chart / table fixtures) instead of PIL text cards (PR #354).
- en-US: regenerate via `scripts/generate_gate_demo_videos.py` (Playwright scroll of `scripts/gate_demo_pages/`).
- zh-TW：登入閘 demo 改為實際下滑該分頁風格畫面，不再只有文字卡片。

### Changed

- Live baseline bundle `12718190` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.91] — 2026-10-21

### Fixed

- Ticker typeahead: suggest list stays warm when leaving Home/Macro and returns on Company / Blue Chip (PR #352).
- `sc_ticker_suggest_ui` uses `suspendWhenHidden = FALSE`; client re-opens suggestions after tab switch when input has text.
- en-US: stock input recommendations resume after tab changes.
- zh-TW：股票輸入候選清單在切換分頁後仍可依輸入值跳出。

### Changed

- Live baseline bundle `12718171` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.90] — 2026-10-21

### Fixed

- Full mode after sign-in: still-locked sidebar items (ACL / points-gated persist-B) keep guest-identical lock chrome (lock icon + light gray / `.ynow-sidebar-locked`) and are not hidden (PR #353).
- Font Awesome `.fas` display no longer overrides `.ynow-menu-lock` hide — unlock-after-login (A) tabs drop orphan lock glyphs cleanly.
- en-US: post-login still-locked nav matches guest locked style; A tabs unlock normally; Lite omit unchanged.
- zh-TW：登入後仍鎖定的側邊欄項目維持鎖頭圖示＋淺灰（與未登入鎖上相同），不會隱藏消失；僅登入解鎖項目正常解鎖。

### Changed

- Live baseline bundle `12718113` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.89] — 2026-10-21

### Fixed

- Macro & Market Trends (`macro_market` / 大盤): zh-TW first paint no longer flashes English; index KPI skeleton paints with lazy HTML while quotes / HTCDI load (PR #351).
- en-US: bake locale into Macro chrome; progressive index quotes; defer HTCDI past first paint.
- zh-TW：總體經濟與大盤趨勢首屏繁中文案與指數 KPI 骨架同步出現，避免長時間空白／英文殘影。

### Changed

- Live baseline bundle `12718055` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.88] — 2026-10-20

### Changed

- Ship after Neon→Postgres account-store naming cleanup (PR #335 / C-STRUCT-01) and related hygiene merges on tip.
- Live baseline bundle `12716154` (`scripts/DEPLOY_BASELINE.txt`).

## [v25.87] — 2026-10-20

### Added

- Major-version must-click update reminder for signed-in users; patch ships still use flame click only (no force logout) — PR #324.
- Supabase `service_role` inject path for account delete / Auth purge — PR #327.

### Changed

- Membership lock A/B unify and delete-account auth follow-ups — PRs #325–#326.
- Baseline bundles `12715820` / `12715846`.

## [v25.86] — 2026-10-20

### Changed

- Intermediate redeploys while landing major-update reminder fixtures and related UI (git shows bump/record commits; see baseline history around bundles `12715728`–`12715787`).

## [v25.85] — 2026-10-20

### Added

- Member **Delete account** hard purge in Account workspace — PR #323.
- PYN point numerals use logo blue–green flow — PR #321.

### Changed

- Gate-demo video refresh (~10s teasers) — PR #322.
- Baseline bundle `12715045`.

## [v25.84] — 2026-10-20

### Changed

- PYN logo-flow / merge of delete-account line onto live tip; baseline bundle `12715019`.

## [v25.83] — 2026-10-20

### Changed

- Gate-demo refresh and PYN logo-flow ships on master tip; baseline bundles `12714947` / `12714968` / `12714993`.

## [v25.82] — 2026-10-20

### Fixed

- Post-login auth chrome: Sign out only; keep ACL-locked sidebar dimming — PR #320.

## [v25.81] — 2026-10-20

### Fixed

- Sysadmin view-as shows the target user’s real session UI — PR #319.

## [v25.80] — 2026-10-20

### Fixed

- After login show only Sign out; guest `display:!important` no longer leaves Sign in/Register visible; ACL locks stay dimmed.
- Lite omit Asset Transmission Root from sidebar (guest-locked / Full-only omit set) — PR #318.

### Notes

- Earlier `v25.xx` ships exist in git / shinyapps history; add entries here when re-documenting with evidence. Prefer updating this file in the version-bump commit or immediately after deploy, then run `bash scripts/record_github_release.sh <version>`.

