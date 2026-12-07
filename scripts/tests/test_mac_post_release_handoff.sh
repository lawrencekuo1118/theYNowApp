#!/usr/bin/env bash
# Offline checks for Mac post-release sync handoff (no Mac paths required).
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT"
TMP="$(mktemp -d)"
cp "$ROOT/scripts/PENDING_MAC_SYNC.env" "$TMP/pending.orig"
trap 'cp "$TMP/pending.orig" "$ROOT/scripts/PENDING_MAC_SYNC.env"; rm -rf "$TMP"' EXIT

fail=0
pass() { printf 'PASS %s\n' "$*"; }
fail_msg() { printf 'FAIL %s\n' "$*"; fail=1; }

# 0) Durable catch-up seed on this branch is pending for the live tip.
if grep -q '^status=pending$' "$TMP/pending.orig" \
  && grep -q '^display_version=v28.84$' "$TMP/pending.orig" \
  && grep -q '^bundle_id=12904897$' "$TMP/pending.orig" \
  && ! grep -q '^status=synced$' "$TMP/pending.orig"; then
  pass "seed marker is pending v28.84 (not a fake sync)"
else
  fail_msg "PENDING seed is not pending v28.84 / bundle 12904897"
fi

# 1) Soft-skip without Mac paths must write PENDING and exit 0.
export YNOW_CODING="$TMP/no-coding"
export YNOW_ONEDRIVE="$TMP/no-onedrive"
export YNOW_SKIP_MAC_SYNC_HANDOFF=0
export YNOW_MAC_SYNC_NO_DISPATCH=1
# Avoid real workflow_dispatch during test.
bash "$ROOT/scripts/mac_post_release_sync_handoff.sh" --no-dispatch --reason unit_test >/tmp/ynow-handoff-out.txt
if grep -q '^status=pending$' "$ROOT/scripts/PENDING_MAC_SYNC.env"; then
  pass "handoff writes status=pending"
else
  fail_msg "PENDING_MAC_SYNC.env missing status=pending"
fi
if grep -q '^reason=unit_test$' "$ROOT/scripts/PENDING_MAC_SYNC.env"; then
  pass "handoff records reason"
else
  fail_msg "reason not recorded"
fi

# 2) post_release_local_sync soft-skip path exits 0 and writes pending
#    when handoff is not skipped.
YNOW_MAC_SYNC_NO_DISPATCH=1 bash "$ROOT/scripts/post_release_local_sync.sh" >/tmp/ynow-prs-out.txt \
  || fail_msg "post_release soft-skip should exit 0"
if grep -q '^status=pending$' "$ROOT/scripts/PENDING_MAC_SYNC.env"; then
  pass "post_release soft-skip leaves status=pending"
else
  fail_msg "post_release soft-skip did not leave pending"
fi

# 3) clear_pending marks synced (local only; does not pretend a Mac sync happened in git)
bash "$ROOT/scripts/clear_pending_mac_sync.sh" "v0.00-test" >/dev/null
if grep -q '^status=synced$' "$ROOT/scripts/PENDING_MAC_SYNC.env"; then
  pass "clear marks synced"
else
  fail_msg "clear_pending did not mark synced"
fi

# 4) --commit records pending in git and a same-reason retry does not add a commit.
REPO="$TMP/repo"
mkdir -p "$REPO/scripts"
git -C "$REPO" init -q
git -C "$REPO" config user.email "handoff-test@example.com"
git -C "$REPO" config user.name "handoff-test"
cat >"$REPO/scripts/DEPLOY_BASELINE.txt" <<'EOF'
display_version=v28.84
commit=0a24c91767ff0901f9af7148a61f12950d17cce1
aligned_git=0a24c91767ff0901f9af7148a61f12950d17cce1
bundleId=12904897
EOF
cat >"$REPO/scripts/PENDING_MAC_SYNC.env" <<'EOF'
status=synced
display_version=v28.70
bundle_id=12856577
EOF
git -C "$REPO" add scripts
git -C "$REPO" commit -q -m "init synced marker"
YNOW_MAC_SYNC_REPO_ROOT="$REPO" YNOW_MAC_SYNC_NO_DISPATCH=1 \
  bash "$ROOT/scripts/mac_post_release_sync_handoff.sh" --no-dispatch --commit --reason cloud_soft_skip_missing_paths \
  >/tmp/ynow-handoff-commit.txt
if grep -q '^status=pending$' "$REPO/scripts/PENDING_MAC_SYNC.env" \
  && grep -q '^display_version=v28.84$' "$REPO/scripts/PENDING_MAC_SYNC.env" \
  && git -C "$REPO" diff --quiet -- scripts/PENDING_MAC_SYNC.env \
  && git -C "$REPO" log -1 --pretty=%s | grep -q 'record pending Mac post-release sync for v28.84'; then
  pass "commit flag lands pending v28.84"
else
  fail_msg "commit flag did not land pending v28.84"
fi
before="$(git -C "$REPO" rev-parse HEAD)"
YNOW_MAC_SYNC_REPO_ROOT="$REPO" YNOW_MAC_SYNC_NO_DISPATCH=1 \
  bash "$ROOT/scripts/mac_post_release_sync_handoff.sh" --no-dispatch --commit --reason cloud_soft_skip_missing_paths \
  >/tmp/ynow-handoff-commit2.txt
after="$(git -C "$REPO" rev-parse HEAD)"
if [[ "$before" == "$after" ]]; then
  pass "same version/reason retry does not churn a commit"
else
  fail_msg "retry created another commit"
fi

# 5) tip-ship commits the marker before land and does not discard it.
TIP="$ROOT/.github/workflows/tip-ship.yml"
commit_line="$(grep -n -- '--commit' "$TIP" | head -1 | cut -d: -f1 || true)"
land_line="$(grep -n 'tip_ship_land_commits.sh' "$TIP" | head -1 | cut -d: -f1 || true)"
if [[ -n "$commit_line" && -n "$land_line" && "$commit_line" -lt "$land_line" ]]; then
  pass "tip-ship --commit step is before land"
else
  fail_msg "tip-ship does not commit pending before land (commit=${commit_line:-none} land=${land_line:-none})"
fi
if grep -q 'not committed —' "$TIP"; then
  fail_msg "tip-ship still drops the pending marker as uncommitted"
else
  pass "tip-ship no longer drops the marker as uncommitted"
fi
if grep -q 'scripts/PENDING_MAC_SYNC.env' "$TIP" && grep -q 'Mac handoff path' "$TIP"; then
  pass "auto-gate excludes the Mac handoff marker from shinyapps ship"
else
  fail_msg "auto-gate missing Mac handoff ship exclusion"
fi

# 6) Workflow file present
if [[ -f "$ROOT/.github/workflows/post-release-mac-sync.yml" ]]; then
  pass "workflow present"
else
  fail_msg "missing post-release-mac-sync.yml"
fi

# 7) launchd assets present
if [[ -f "$ROOT/scripts/macos/com.theynow.post-release-sync.plist" \
   && -f "$ROOT/scripts/macos/install-post-release-sync-launchd.sh" \
   && -f "$ROOT/scripts/macos/run_auto_post_release_sync.sh" ]]; then
  pass "macos automation assets present"
else
  fail_msg "missing macos automation assets"
fi

# 8) Mac catch-up discards a local marker rewrite so ff-only can proceed.
if grep -q 'scripts/PENDING_MAC_SYNC.env' "$ROOT/scripts/macos/run_auto_post_release_sync.sh" \
  && grep -q 'git checkout -- scripts/PENDING_MAC_SYNC.env' "$ROOT/scripts/macos/run_auto_post_release_sync.sh"; then
  pass "mac auto-sync drops a local marker rewrite before ff-only"
else
  fail_msg "mac auto-sync does not clear a local PENDING rewrite before merge"
fi
MAC_YML="$ROOT/.github/workflows/post-release-mac-sync.yml"
merge_line="$(grep -n 'git merge --ff-only' "$MAC_YML" | head -1 | cut -d: -f1 || true)"
auto_line="$(grep -n 'run_auto_post_release_sync.sh' "$MAC_YML" | head -1 | cut -d: -f1 || true)"
if [[ -z "$merge_line" || ( -n "$auto_line" && "$auto_line" -lt "$merge_line" ) ]]; then
  pass "self-hosted Mac job does not ff-only before run_auto drops a dirty marker"
else
  fail_msg "self-hosted Mac job merges before run_auto (merge=${merge_line} auto=${auto_line})"
fi

if [[ "$fail" -ne 0 ]]; then
  echo "FAILED"
  exit 1
fi
echo "ALL PASS"
exit 0
