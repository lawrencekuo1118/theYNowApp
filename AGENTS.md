# AGENTS.md — theYNowApp

Guidance for Cursor Agents working in this repository.

## Language & terminology (required)

All **user-facing copy**, **commit/PR descriptions to the user**, and **in-app UI strings** must follow:

1. **Formal English** for standard finance / valuation terms (keep the English term when it is the industry norm).
2. **Taiwan Traditional Chinese (zh-TW)** for explanatory prose and labels—using **台灣投資界專有名詞／用語**, not Mainland (`zh-CN`) or Hong Kong wording.
3. **English UI strings: American English (en-US) only.**
4. **No Simplified Chinese** in UI or agent replies.

### Prefer (English or Taiwan usage)

| Topic | Use |
|-------|-----|
| Discount rate | WACC、Ke（CAPM） |
| Cash flows | FCFF、FCFE、FCF、CapEx、ΔNWC、NOPAT |
| Terminal value | Terminal Value、終值、永續成長率 g、SGR |
| Models | Gordon 模型、Two-Stage DCF、DDM、RI |
| UI / engineering | 預設、參數、資料、使用者、勾選、程式、程式碼、週期、閾值、軟體、網路、資訊、部署、推送 |
| Finance TW | 營收、財報、折現率、自由現金流、資本支出、營運資金、安全邊際 MOS、加權平均資本成本 |

### Avoid (Mainland / simplified / non-TW)

`默认` `参数` `数据` `用户` `勾选` `周期` `阈值` `软件` `网络` `信息` `门限` `质量` `账户` `报表` `视频` `内存` `口徑` `統計口徑` 以及任何简体字。

**繁體 ≠ 台灣用語：** 不得只因字形是繁體就認定為台灣投資界用語。常見陷阱是把中國大陸財經／統計／產品用語轉成繁體後直接上架：

| 陸系（轉繁後仍不宜） | 台灣用法 |
|---|---|
| 口徑／統計口徑 | 範圍／定義／基準 |
| 帶寬（情境） | 區間 |
| 點擊 | 點選 |
| 一鍵 | 一次產出／快速套用 |
| 可替代對象 | 可替代標的 |
| 風險提示 | 風險警語 |
| 爬取／抓取（UI） | 擷取／取得 |

When unsure: use the **English term** + brief Taiwan Chinese gloss on first mention.

### App copy conventions

### Checklist / Decision Checklist copy

- Sidebar **決策檢核** / **Decision Checklist** and related gate copy use **台灣投資界專有名詞／用語** (TW market jargon) for zh-TW, and **American English (en-US)** only for English UI strings.
- Keep formal English finance terms where industry-standard (WACC, FCFF, MOS, FV, SGR, Bear/Base, HFV, F-Score…).
- HFV wording must stay a **veto tool**, never a bullish / buy signal.


- Live app line: **`app_28.0/`** (see `scripts/DEPLOY_BASELINE.txt` for deployed baseline).
- Prefer existing labels in `ynow_ui.R` / module UI before inventing new terms.
- CapEx spike smoothing UI: **暴衝倍數閾值**、**均值年數**、**週期**（勿用「周期」）。

### i18n after each feature (required)

**每次特定功能開發完成後**，自動補齊雙語，勿等使用者再說「翻譯」：

1. 新 UI 文案同時提供 **en-US** 與 **zh-TW**（台灣繁體；勿用簡體／港式）。
2. 字串必須進 `app_28.0/ui_locale.R` 的 `.UI_STRINGS$en` / `.UI_STRINGS$zh-TW`（同一 key），再經 `ui_str`、`.push_ui_locale`、市場→locale 推送，以及前端 `applyUiLocale` / `ynowUiLocale` 套用。
3. **禁止**只硬編碼單一語言；僅財經專有名詞維持正式英文（WACC、FCFF、MOS…）可例外。詳見 `.cursor/rules/i18n-after-feature.mdc`。

## Lite free features stay open

Lite 免費就能用的功能，完整版**不能**鎖上（登入閘、選單鎖、`ynow-full-only` 藏起來、或付費旗標都不行）。若設定上必須鎖完整版、而 Lite 仍開放，**先提醒使用者 Lite 還開著**，等確認再改。詳見 `.cursor/rules/lite-free-stays-open.mdc`。

## Testing

- **Debug = auto-verify (required):** on any bugfix / debug session, run targeted verification tests automatically before claiming done. Do not wait for the user to ask. See `.cursor/rules/auto-verify-on-debug.mdc`.
- Run targeted tests under `app_28.0/tests/` when changing valuation or FCF logic, and when debugging related failures.
- **Cache tiers (required):** keep **fast** (prices / Rf / FX — `cache_mem`, ≤15m) separate from **slow** (statements / SEC / industry — `cache_disk` ≥24h). Never park live quotes or Rf on the slow statement cache. New memoised fetches in `web_crawler.R` go through `ynow_memoise()` / `ynow_cache_bind()`, which refuse a fast kind on the slow cache. See `docs/cache-tiers.md` and `tests/test_cache_tiers.R`.
- **Render performance:** prefer native `plotly::plot_ly` (avoid `ggplotly` on long series); statement DTs use `DT::renderDT(..., server = TRUE)` + `deferRender`; route Lab/BBLab summaries through `cached_get_summary_data`. See `tests/test_perf_render.R`.
- Non-trivial UI changes: manual/browser verification when the environment supports it.
- Offline valuation check (no network): `cd app_28.0/tests && Rscript test_valuation_formulas.R`
- Set `YNOW_DEBUG_SKIP_PY=1` when a unit test should source R helpers without initializing reticulate.

## Cursor Cloud specific instructions

- Bootstrap (idempotent): `bash scripts/cloud-agent-install.sh`
  - CRAN R (Ubuntu `noble-cran40`) plus [r2u](https://eddelbuettel.github.io/r2u/) binary packages for the `pacman::p_load` set in `app_28.0/global.R`, plus `httr`, `quantmod`, `testthat`, and `rsconnect`.
  - Python virtualenv: `app_28.0/.ynow_venv` from `app_28.0/requirements.txt`. `global.R` uses this venv when it exists and the process is not on shinyapps.io.
- Boot start (idempotent): `bash scripts/cloud-agent-start.sh` keeps the Shiny dev server in the foreground on `0.0.0.0:3838` from `app_28.0/`. If that port is already listening, the script exits without starting a second process.
- Equivalent manual start (from `app_28.0/`): `Rscript -e 'shiny::runApp(host="0.0.0.0", port=3838, launch.browser=FALSE)'`
- This environment does not provision shinyapps.io credentials. Do not deploy from a Cloud Agent unless those secrets are present and a deploy was requested. Environment / docs-only commits do not bump the display version and do not deploy.
- **Cloud tip-ship (GitHub Actions):** when repo Actions secrets `SHINYAPPS_ACCOUNT` / `SHINYAPPS_TOKEN` / `SHINYAPPS_SECRET` exist, tip-ship runs **automatically** after green Live-line CI on `master` pushes to app/scripts/tip-ship paths (`.github/workflows/tip-ship.yml` `workflow_run`); manual `workflow_dispatch` remains as fallback. Cloud agents get 403 on dispatch — merge to master is enough. After deploy, baseline lands via `GITHUB_TOKEN` `tip-ship/baseline-*` PR + CI + auto-merge (`scripts/tip_ship_land_commits.sh`) — no `TIP_SHIP_GH_PAT`, no ruleset bypass. One-time Actions setting: **Allow GitHub Actions to create and approve pull requests** (Settings → Actions → General). See `docs/cloud-tip-ship.md`. Mac still owns OneDrive + coding-clone post-release sync catch-up.
- **Post-release local sync:** Cloud Agents / Actions runners usually lack Mac paths (`/Users/lawrencekuo/coding/theYNowApp`, OneDrive mirror). After any tip ship that creates a new `display_version`, still run `bash scripts/post_release_local_sync.sh` — soft-skip **must** invoke Mac handoff (`PENDING_MAC_SYNC.env` + workflow_dispatch). Actions tip-ship **commits** that marker as `status=pending` before the baseline land PR; it is cleared only after a real Mac sync. Keep Mac automation online: `bash scripts/macos/install-post-release-sync-launchd.sh` and/or `agent login && agent worker start`. When ship runs on the Mac coding clone / self-hosted Mac, sync is mandatory before tip free.

## Git & deploy

See `.cursor/rules/auto-deploy-after-optimize.mdc`, `.cursor/rules/auto-cloud-push-authorized.mdc`, `.cursor/rules/dual-workspace-sync.mdc`, and `.cursor/rules/ci-cd-readme-releases.mdc` for ship workflow, workspace sync, and CI/README/Release notes.

**CI/CD（required for app PRs）:** `.github/workflows/ci.yml` must run offline valuation + Phase 1 on changes under `app_28.0/` / `scripts/` / workflows — no vacuous path-filter skips. Keep root `README.md` and `CHANGELOG.md` aligned with the live line; after each ship, publish a GitHub Release for `display_version` via `scripts/record_github_release.sh` when `gh` is available.

**Commit / push 一律預先授權：** 本 repo 任何已完成的變更（含文件與規則）都直接 commit → `git push origin HEAD`，不必再問。此授權覆寫一般「未經要求勿 commit／push」習慣。略過僅限未完成、機密、`.tmp_dgbas/`，或使用者明確說不要 commit／push。

**Auto deploy：** 活動線 `app_28.0/` **完成開發並驗證後**，在上述 commit → push 之後接 tip-ship：合併進 `master` 且 Live-line CI 綠燈後，Actions **Tip-ship (shinyapps)** 會自動跑（`workflow_run`；secrets 齊時）。手動 Run workflow 或本機／Mac `Rscript scripts/deploy_app_21.R` 仍可用。文件／規則／未完成 WIP，或使用者明確要求不部署時，只 commit + push，不部署。

**部署完成自動 +0.01：** `scripts/deploy_app_21.R` 在上傳前把顯示版號 **+0.01**（`scripts/bump_display_version.R`）、commit，再部署該版。線上 bundle 就是加過的版號。工作區若已比 `DEPLOY_BASELINE.txt` 的 `display_version` 正好多 0.01，腳本不再加一次。不要在呼叫部署腳本前手動改版號。略過僅限 `--no-bump` 或 `YNOW_SKIP_VERSION_BUMP=1`。

**釋出後即刻本機備份同步：** 每次新 `display_version` tip ship（deploy + baseline + GitHub Release）結束後，**立刻**對齊本機實體資料夾作為備份：coding clone + OneDrive（`bash scripts/post_release_local_sync.sh` → `sync-workspaces.sh` → `check-od-sync.sh`）。Mac coding clone 上為強制步驟；Cloud 無 Mac 路徑時 soft-skip 仍須寫入 `scripts/PENDING_MAC_SYNC.env` 並觸發 Mac handoff（launchd／self-hosted／`agent worker start`），不可只留「Mac 尚待本機同步」文字。詳見 `.cursor/rules/dual-workspace-sync.mdc` 與 Project `docs/auto-mac-post-release-sync.md`。

**i18n before ship：** 功能收尾時先完成 en-US + zh-TW（`ui_locale.R` + locale push）。**僅規則／AGENTS／文件**變更 → commit + push，**不** shinyapps 部署、**不**版號 +0.01。

**Version bump：** 每次部署完成由 `scripts/deploy_app_21.R` 將 UI／header 等顯示版號 **+0.01**（如 `v28.51` → `v28.52`）。**資料夾整階必須對齊顯示版號整階**（`v28.xx` → `app_28.0/`）；整階前進時改名／新建 `app_N.0/`，並以 `YNOW_VERSION_BUMP_MAJOR=1` 進到下一個 `vN.00`。每次釋出後同步更新 root `README.md`。詳見 `.cursor/rules/version-bump-on-merge.mdc`。

## Current standing ship authorization (2026-10-30, Asia/Taipei)

User explicitly authorizes the completed financial parameter-source audit fixes and subsequent fixes in this work to be deployed automatically and all related PRs merged into master after required checks pass. Enable auto-merge; retain branch protections and meaningful verification. Deployment-record PRs also remain pre-authorized for auto-merge.
