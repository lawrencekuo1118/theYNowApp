# Cloud tip-ship (GitHub Actions)

Tip-ship the live line (`app_28.0/`) to shinyapps.io **without** the Mac coding clone.

Workflow: [`.github/workflows/tip-ship.yml`](../.github/workflows/tip-ship.yml)  
Deploy entrypoint: `Rscript scripts/deploy_app_21.R`  
Baseline recorder: `Rscript scripts/record_deploy_baseline.R`  
Land helper: `bash scripts/tip_ship_land_commits.sh`

## How auto-deploy works (no UI click)

1. Merge (or push) to **`master`** changes under `app_28.0/**` or `scripts/**` (Mac handoff marker paths, `app_28.0/tests/**`, `scripts/tests/**`, and a `tip-ship.yml`-only edit do not upload a bundle; use **Run workflow** if that YAML change still needs a ship). A push that also changes other app or script paths still ships.
2. **Live-line CI** runs offline checks on that push.
3. On **success**, Tip-ship starts via `workflow_run` (no `workflow_dispatch`, no PAT).
4. Gate skips: `github-actions[bot]` pushes (bump/baseline land → no ship loop), chore bump/baseline messages, and non-ship paths (e.g. README/CHANGELOG-only).
5. Ships only when branch tip still equals the green CI SHA (if master moved, a newer CI owns the tip).

Cloud agents still get **403** on `workflow_dispatch` — that is fine: **merge to master is enough** for ship. Manual **Actions → Tip-ship (shinyapps) → Run workflow** remains as a fallback / retry (`skip_bump`).

## Lawrence checklist — repo Actions secrets

Add under **Settings → Secrets and variables → Actions** (names only; never commit values):

| Secret | Required | Source |
|---|---|---|
| `SHINYAPPS_ACCOUNT` | **yes** | shinyapps.io account name |
| `SHINYAPPS_TOKEN` | **yes** | https://www.shinyapps.io/admin/#/tokens |
| `SHINYAPPS_SECRET` | **yes** | same tokens page |

**Land path (no PAT / no ruleset bypass):** deploy → bump + baseline commits on the runner → push `tip-ship/baseline-*` with job `GITHUB_TOKEN` → open PR into the ship branch → dispatch Live-line CI → wait for that **`workflow_dispatch`** run (ignore sibling `pull_request` runs that conclude `action_required` with no jobs — common for `GITHUB_TOKEN`-opened PRs that need workflow approval) → publish `offline-checks` commit status when needed (ruleset requires that context; dispatch check runs alone often do not appear on the PR rollup) → enable auto-merge → wait until **MERGED** → Release. Superseded open `tip-ship/baseline-*` PRs are auto-closed.

Do **not** add `TIP_SHIP_GH_PAT`. Do **not** require `github-actions[bot]` ruleset bypass for tip-ship land.

### One-time GitHub **Actions** setting (not a secret, not ruleset bypass)

`GITHUB_TOKEN` can open land PRs only when this is enabled:

1. Repo **Settings → Actions → General → Workflow permissions**
2. Check **Allow GitHub Actions to create and approve pull requests**
3. Save (typically with “Read and write permissions”)

Without it, tip-ship uploads succeed then land fails with `Resource not accessible by integration` / `createPullRequest` (branch `tip-ship/baseline-*` is left on the remote for a manual/Cursor PR).

Optional repo **variables** (not secrets):

| Variable | Default if unset |
|---|---|
| `SHINYAPPS_APP_NAME` | `TheYNowApp` |
| `SHINYAPPS_APP_ID` | `10907657` |

Allow-listed `YNOW_*` secrets — **required when live restore alone lacks OAuth + account DB** (do **not** ship a thinner `.Renviron`; do not set `YNOW_ALLOW_MISSING_*`):

- `YNOW_DB_HOST`, `YNOW_DB_NAME`, `YNOW_DB_USER`, `YNOW_DB_PASSWORD`, `YNOW_DB_PORT`, `YNOW_DB_SSLMODE`, `YNOW_DATABASE_URL`
- `YNOW_SUPABASE_URL`, `YNOW_SUPABASE_ANON_KEY`, `YNOW_SUPABASE_SERVICE_ROLE`
- `YNOW_GOOGLE_CLIENT_ID`, `YNOW_GOOGLE_CLIENT_SECRET`

`deploy_app_21.R` restores live `.Renviron` by default (workflow pre-configures `rsconnect::setAccountInfo` from `SHINYAPPS_*`), then merges any of the above from process env via `inject_renviron_from_env.R`.

## What the workflow does

1. Guards that `SHINYAPPS_ACCOUNT` / `TOKEN` / `SECRET` exist (fails with a checklist in the job summary if not).
2. Checks out a **branch** only (default `master`); refuses detached SHA/tag refs.
3. Installs system libs (`libpq-dev`, `libsodium-dev`, xml/font libs, …) + the **full** app package set via `scripts/install_deploy_app_packages.R` (boot `p_load` + Neon/async + snapshot extras). Thin installs omit packages from the rsconnect manifest and cause shinyapps **exit status 1**. Configures rsconnect from `SHINYAPPS_*`.
4. Runs `deploy_app_21.R` with `YNOW_SKIP_GITHUB_RELEASE=1` (+0.01 bump → upload → `display_version` commit). Preflight refuses ship if required packages are missing.
5. Runs `record_deploy_baseline.R` (full `DEPLOY_BASELINE.txt` with live `bundleId` / commit).
6. **Commits** `scripts/PENDING_MAC_SYNC.env` as `status=pending` for that `display_version` (before land). A retry with the same version, bundle, and reason leaves the marker in place.
7. **Lands** bump + baseline + pending marker via `scripts/tip_ship_land_commits.sh` (PR + CI + auto-merge). Fails the job if the land PR never merges.
8. Runs `record_github_release.sh` targeting the **merged** SHA (fallback: ship tip).
9. Dispatches **Post-release Mac local sync** without rewriting the committed marker. The file stays `pending` until a Mac host with the coding clone and OneDrive mirror actually syncs. Cloud runners cannot do that physical sync.

## If land still fails

1. If the log shows `Resource not accessible by integration` / `createPullRequest`: enable the Actions setting above, then re-run Tip-ship (`skip_bump` if the upload already succeeded) or open a PR from the pushed `tip-ship/baseline-*` branch.
2. If the log shows `Live-line CI run … concluded action_required`: the land wait picked a blocked `pull_request` suite. Current `tip_ship_land_commits.sh` prefers `workflow_dispatch` and skips `action_required`; re-run Tip-ship after that fix is on the ship branch.
3. Otherwise check the land PR URL, Live-line CI **workflow_dispatch** on that branch, and auto-merge state. Tip-ship must publish the `offline-checks` **status** (Statuses:write) before ruleset merge; then re-run if needed.

Do **not** add `TIP_SHIP_GH_PAT` or a ruleset bypass for this path.

## Residual (Mac-owned)

- Coding clone + OneDrive physical backup sync remains **Mac-side** (launchd / self-hosted runner labels `self-hosted`, `macOS`, `theynow` / Cursor `agent worker start`).
- Prefer cloud tip-ship when the three `SHINYAPPS_*` secrets are configured; Mac remains preferred for local iteration and mandatory for post-release OneDrive catch-up.

## Out of scope / do not

- Do not paste secret values into PRs, chat, or YAML.
- Do not tip-ship paused PR #801 from this workflow setup work.
- Do not put shinyapps deploy steps into `.github/workflows/ci.yml` (keep Live-line CI offline-only; auto ship stays in `tip-ship.yml` via `workflow_run`).
