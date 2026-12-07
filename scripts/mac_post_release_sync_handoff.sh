#!/usr/bin/env bash
# Cloud → Mac tip-ship handoff for post-release local backup sync.
#
# When Cloud soft-skips (no CODING/ONEDRIVE paths), record a pending marker and
# try to wake durable Mac automation (GH workflow_dispatch). Does not fail the
# Cloud ship; prints exact operator / Mac-worker commands.
#
# Usage:
#   bash scripts/mac_post_release_sync_handoff.sh
#   bash scripts/mac_post_release_sync_handoff.sh --reason cloud_soft_skip
#   bash scripts/mac_post_release_sync_handoff.sh --from-ci
#   bash scripts/mac_post_release_sync_handoff.sh --from-ci --no-dispatch --commit
#   bash scripts/mac_post_release_sync_handoff.sh --from-ci --dispatch-only
#
# Env:
#   YNOW_SKIP_MAC_SYNC_HANDOFF=1 — no-op
#   YNOW_MAC_SYNC_NO_DISPATCH=1 — do not call gh workflow run
#   YNOW_MAC_SYNC_REPO_ROOT — override repo root (tests)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
if [[ -n "${YNOW_MAC_SYNC_REPO_ROOT:-}" ]]; then
  REPO_ROOT="$(cd "$YNOW_MAC_SYNC_REPO_ROOT" && pwd)"
else
  REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
fi
PENDING="$REPO_ROOT/scripts/PENDING_MAC_SYNC.env"
BASELINE="$REPO_ROOT/scripts/DEPLOY_BASELINE.txt"
REASON="cloud_soft_skip"
FROM_CI=0
NO_DISPATCH=0
COMMIT=0
DISPATCH_ONLY=0

while [[ $# -gt 0 ]]; do
  case "$1" in
    --from-ci) FROM_CI=1; shift ;;
    --no-dispatch) NO_DISPATCH=1; shift ;;
    --commit) COMMIT=1; shift ;;
    --dispatch-only) DISPATCH_ONLY=1; shift ;;
    --reason)
      REASON="${2:-cloud_soft_skip}"
      shift 2
      ;;
    --reason=*)
      REASON="${1#--reason=}"
      shift
      ;;
    *)
      printf '[ynow-mac-sync-handoff] WARN: unknown arg %s\n' "$1" >&2
      shift
      ;;
  esac
done

log() { printf '[ynow-mac-sync-handoff] %s\n' "$*"; }
warn() { printf '[ynow-mac-sync-handoff] WARN: %s\n' "$*" >&2; }

if [[ "${YNOW_SKIP_MAC_SYNC_HANDOFF:-}" == "1" ]]; then
  log "YNOW_SKIP_MAC_SYNC_HANDOFF=1 — skip"
  exit 0
fi

if [[ "${YNOW_MAC_SYNC_NO_DISPATCH:-}" == "1" ]]; then
  NO_DISPATCH=1
fi

baseline_field() {
  local key="$1"
  [[ -f "$BASELINE" ]] || return 0
  sed -n "s/^${key}=//p" "$BASELINE" | head -1 | tr -d '[:space:]'
}

DISPLAY_VERSION="$(baseline_field display_version)"
BASELINE_COMMIT="$(baseline_field commit)"
[[ -z "$BASELINE_COMMIT" ]] && BASELINE_COMMIT="$(baseline_field aligned_git)"
BUNDLE_ID="$(baseline_field bundleId)"
NOW="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
REQUESTED_BY="${YNOW_MAC_SYNC_REQUESTED_BY:-handoff}"
if [[ "$FROM_CI" == "1" ]]; then
  REQUESTED_BY="github-actions"
fi

if [[ -z "$DISPLAY_VERSION" ]]; then
  warn "No display_version in DEPLOY_BASELINE.txt — still writing pending stub."
  DISPLAY_VERSION="unknown"
fi

pending_field() {
  local key="$1"
  [[ -f "$PENDING" ]] || return 0
  sed -n "s/^${key}=//p" "$PENDING" | head -1 | tr -d '[:space:]'
}

# Same version + bundle + reason already pending: keep requested_at so a
# tip-ship retry does not churn another commit. A new version or reason rewrites.
ALREADY=0
if [[ "$DISPATCH_ONLY" != "1" && "$(pending_field status)" == "pending" \
  && "$(pending_field display_version)" == "$DISPLAY_VERSION" \
  && "$(pending_field bundle_id)" == "$BUNDLE_ID" \
  && "$(pending_field reason)" == "$REASON" \
  && -n "$DISPLAY_VERSION" ]]; then
  ALREADY=1
  log "Already pending for ${DISPLAY_VERSION} (bundle ${BUNDLE_ID:-?}, reason ${REASON}) — leaving marker."
fi

if [[ "$DISPATCH_ONLY" == "1" ]]; then
  log "Dispatch-only: not rewriting $PENDING"
elif [[ "$ALREADY" != "1" ]]; then
  umask 022
  mkdir -p "$(dirname "$PENDING")"
  cat >"$PENDING" <<EOF
# Machine-readable handoff for Mac coding + OneDrive post-release sync.
# Written when Cloud tip ships soft-skip (no Mac paths). Cleared when
# scripts/post_release_local_sync.sh succeeds on a host with Mac paths.
# Mac launchd / self-hosted worker / GH self-hosted runner reads this.
status=pending
display_version=${DISPLAY_VERSION}
baseline_commit=${BASELINE_COMMIT}
bundle_id=${BUNDLE_ID}
reason=${REASON}
requested_at=${NOW}
requested_by=${REQUESTED_BY}
note=Run on Mac: bash scripts/post_release_local_sync.sh --force && bash scripts/check-od-sync.sh
EOF
  log "Wrote pending marker: $PENDING ($DISPLAY_VERSION)"
fi

commit_pending_marker() {
  [[ "$COMMIT" == "1" ]] || return 0
  [[ "$DISPATCH_ONLY" == "1" ]] && return 0
  local rel="scripts/PENDING_MAC_SYNC.env"
  if ! git -C "$REPO_ROOT" rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    warn "Not a git repo — pending marker written but not committed."
    return 0
  fi
  if ! git -C "$REPO_ROOT" config user.email >/dev/null 2>&1; then
    git -C "$REPO_ROOT" config user.email "${GIT_AUTHOR_EMAIL:-41898282+github-actions[bot]@users.noreply.github.com}"
    git -C "$REPO_ROOT" config user.name "${GIT_AUTHOR_NAME:-github-actions[bot]}"
  fi
  git -C "$REPO_ROOT" add -- "$rel"
  if git -C "$REPO_ROOT" diff --cached --quiet -- "$rel"; then
    log "PENDING unchanged — no commit"
    return 0
  fi
  local msg_file tree parent new_sha
  msg_file="$(mktemp)"
  cat >"$msg_file" <<EOF
chore: record pending Mac post-release sync for ${DISPLAY_VERSION}

Cloud tip-ship has no Mac coding/OneDrive paths. The marker stays pending until a real coding clone + OneDrive sync clears it.
EOF
  if git -C "$REPO_ROOT" commit -F "$msg_file" -- "$rel"; then
    log "Committed pending marker for ${DISPLAY_VERSION}"
    rm -f "$msg_file"
    return 0
  fi
  warn "git commit failed; trying commit-tree"
  tree="$(git -C "$REPO_ROOT" write-tree)"
  parent="$(git -C "$REPO_ROOT" rev-parse HEAD)"
  new_sha="$(git -C "$REPO_ROOT" commit-tree "$tree" -p "$parent" -F "$msg_file" || true)"
  rm -f "$msg_file"
  if [[ -z "${new_sha}" ]]; then
    warn "could not commit PENDING_MAC_SYNC.env"
    return 1
  fi
  git -C "$REPO_ROOT" update-ref HEAD "$new_sha"
  log "Committed pending marker via commit-tree (${new_sha})"
}

commit_pending_marker

# Best-effort: wake GH self-hosted Mac workflow (no-op if no runner / no auth).
if [[ "$NO_DISPATCH" == "1" ]]; then
  log "Skipping workflow_dispatch (--no-dispatch)."
elif command -v gh >/dev/null 2>&1; then
  if gh auth status >/dev/null 2>&1 || [[ -n "${GH_TOKEN:-}${GITHUB_TOKEN:-}" ]]; then
    if gh workflow run post-release-mac-sync.yml \
      -f "display_version=${DISPLAY_VERSION}" \
      -f "reason=${REASON}" >/dev/null 2>&1; then
      log "Dispatched workflow post-release-mac-sync.yml for ${DISPLAY_VERSION}"
    else
      warn "Could not dispatch post-release-mac-sync.yml (workflow missing on default branch, permissions, or runner not registered yet)."
      warn "Mac launchd / Cursor self-hosted worker still apply — see docs."
    fi
  else
    warn "gh not authenticated — skip workflow_dispatch."
  fi
else
  warn "gh not installed — skip workflow_dispatch."
fi

cat <<EOF

========== Mac post-release sync REQUIRED ==========
display_version: ${DISPLAY_VERSION}
baseline_commit: ${BASELINE_COMMIT}
bundle_id:       ${BUNDLE_ID}
pending file:    scripts/PENDING_MAC_SYNC.env

BLOCKER (no Cursor self-hosted Mac worker connected from Cloud):
  On the Mac that holds the coding clone + OneDrive mirror, keep a worker online:

    agent login
    agent worker start

  Docs: https://cursor.com/docs/cloud-agent/self-hosted/my-machines

  Optional always-on (no Cursor agent required):
    bash scripts/macos/install-post-release-sync-launchd.sh

  When the Mac is reachable, catch up immediately:
    cd /Users/lawrencekuo/coding/theYNowApp
    git fetch origin master && git checkout master && git merge --ff-only origin/master
    bash scripts/post_release_local_sync.sh --force
    bash scripts/check-od-sync.sh

  Or: bash scripts/macos/run_auto_post_release_sync.sh --force
====================================================
EOF

exit 0
