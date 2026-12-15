#!/usr/bin/env bash
# Regression tests for scripts/worktree-gc: builds a real git fixture (bare
# origin + main checkout + linked and standalone worktrees) and asserts the
# report verdicts and the --gc actions.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
script="$repo_root/scripts/worktree-gc"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

OLD_DATE="2026-04-01T00:00:00"
STALE_TOUCH="2026-04-01"

assert_eq() {
  local got="$1" want="$2" msg="$3"
  if [[ "$got" != "$want" ]]; then
    printf 'FAIL: %s\n  got:  %s\n  want: %s\n' "$msg" "$got" "$want" >&2
    exit 1
  fi
  printf 'ok: %s\n' "$msg"
}

assert_line() {
  local out="$1" pattern="$2" msg="$3"
  if ! grep -qE "$pattern" <<<"$out"; then
    printf 'FAIL: %s\n  missing line matching: %s\n  output:\n%s\n' "$msg" "$pattern" "$out" >&2
    exit 1
  fi
  printf 'ok: %s\n' "$msg"
}

stale_commit() {
  GIT_AUTHOR_DATE="$OLD_DATE" GIT_COMMITTER_DATE="$OLD_DATE" \
    git -C "$1" commit -q -m "$2"
}

# --- fixture -----------------------------------------------------------------
origin="$tmp/origin.git"
git init -q --bare -b master "$origin"

scan="$tmp/scan"
main="$scan/main"
git init -q -b master "$main"
git -C "$main" remote add origin "$origin"
printf 'hello\n' >"$main/file.txt"
git -C "$main" add file.txt
stale_commit "$main" "initial"
git -C "$main" push -q -u origin master

root="$tmp/worktrees-root"
mkdir -p "$root"

wt="$root/wtgc-feat-merged"
git -C "$main" worktree add -q -b feat/merged "$wt"
printf 'merged change\n' >"$wt/file.txt"
git -C "$wt" add file.txt
stale_commit "$wt" "merged work"
touch -d "$STALE_TOUCH" "$wt"
git -C "$main" merge -q --no-edit feat/merged
git -C "$main" push -q origin master

wt_fresh="$root/wtgc-feat-fresh"
git -C "$main" worktree add -q -b feat/fresh "$wt_fresh"
printf 'fresh change\n' >"$wt_fresh/file.txt"
git -C "$wt_fresh" add file.txt
git -C "$wt_fresh" commit -q -m "fresh work"

wt_dirty="$root/wtgc-feat-dirty"
git -C "$main" worktree add -q -b feat/dirty "$wt_dirty"
printf 'dirty change\n' >"$wt_dirty/file.txt"
git -C "$wt_dirty" add file.txt
stale_commit "$wt_dirty" "stale dirty work"
printf 'uncommitted edit\n' >>"$wt_dirty/file.txt"
touch -d "$STALE_TOUCH" "$wt_dirty"

wt_unmerged="$root/wtgc-feat-unmerged"
git -C "$main" worktree add -q -b feat/unmerged "$wt_unmerged"
printf 'unmerged change\n' >"$wt_unmerged/file.txt"
git -C "$wt_unmerged" add file.txt
stale_commit "$wt_unmerged" "stale unmerged work"
touch -d "$STALE_TOUCH" "$wt_unmerged"

# Stale by commit date and mtime, but recently READ: the access-time signal
# must keep this worktree (and distinguish it as recent-access).
wt_access="$root/wtgc-feat-access"
git -C "$main" worktree add -q -b feat/access "$wt_access"
printf 'access change\n' >"$wt_access/file.txt"
git -C "$wt_access" add file.txt
stale_commit "$wt_access" "stale but recently read"
touch -d "$STALE_TOUCH" "$wt_access"
touch -a "$wt_access"

standalone="$root/wtgc-standalone"
git clone -q "$origin" "$standalone"
git -C "$standalone" checkout -q -b feat/standalone origin/master
printf 'standalone change\n' >"$standalone/file.txt"
git -C "$standalone" add file.txt
stale_commit "$standalone" "stale standalone work"
git -C "$standalone" push -q origin feat/standalone
git -C "$main" fetch -q origin
# The sibling main checkout must carry the branch with the same tip for the
# on-main signal to hold for a standalone clone.
git -C "$main" branch -q feat/standalone origin/feat/standalone
git -C "$main" merge -q --no-edit origin/feat/standalone
git -C "$main" push -q origin master
git -C "$standalone" fetch -q origin
touch -d "$STALE_TOUCH" "$standalone"

broken="$root/wtgc-broken"
mkdir -p "$broken"
printf 'gitdir: %s/nonexistent/.git/worktrees/x\n' "$tmp" >"$broken/.git"

# --- report ------------------------------------------------------------------
export XDG_CACHE_HOME="$tmp/cache"
export WORKTREES_GC_SCAN_ROOTS="$scan"

out="$(bash "$script" --root "$root" --no-forge --months 3)"

assert_line "$out" '^REMOVE .*wtgc-feat-merged .*ancestor' "merged stale linked worktree is a REMOVE candidate"
assert_line "$out" '^REMOVE .*wtgc-standalone .*ancestor' "merged stale standalone clone is a REMOVE candidate"
assert_line "$out" '^KEEP .*wtgc-feat-fresh .*recent' "fresh worktree is kept"
assert_line "$out" '^KEEP .*wtgc-feat-access .*recent-access' "recently accessed stale worktree is kept as recent-access"
assert_line "$out" '^KEEP .*wtgc-feat-dirty .*dirty.tracked.' "dirty worktree is kept"
assert_line "$out" '^KEEP .*wtgc-feat-unmerged .*(unpushed|not-merged)' "unmerged worktree is kept"
assert_line "$out" '^BROKEN .*wtgc-broken' "broken worktree is reported"
assert_line "$out" 'summary: 2 remove' "summary counts two candidates"

json="$(bash "$script" --root "$root" --no-forge --months 3 --json)"
assert_eq "$(jq 'length' <<<"$json")" "7" "json output covers every fixture entry"
assert_eq "$(jq '[.[] | select(.status == "REMOVE")] | length' <<<"$json")" "2" "json marks two REMOVE candidates"

# The scan captures atime before touching the directory and restores it after,
# so repeated runs see the same access times instead of their own reads.
assert_eq "$(stat -c %X "$wt")" "$(date -d "$STALE_TOUCH" +%s)" \
  "scan preserves the access time of inspected worktrees"

# --- gc -----------------------------------------------------------------------
# Guard: running from inside a candidate worktree must skip it. Other
# candidates (the standalone clone) are still removed by this run.
out_gc="$(cd "$wt" && bash "$script" --root "$root" --no-forge --months 3 --gc)"
assert_line "$out_gc" '^SKIP \(cwd inside\): ' "gc skips the worktree containing cwd"
assert_line "$out_gc" '^removed: .*wtgc-standalone$' "gc removes the merged standalone clone despite cwd guard"
[[ -d "$wt" ]] || {
  printf 'FAIL: cwd-guarded worktree was removed\n'
  exit 1
}
[[ -d "$standalone" ]] && {
  printf 'FAIL: standalone clone survived gc\n'
  exit 1
}

out_gc="$(bash "$script" --root "$root" --no-forge --months 3 --gc)"
assert_line "$out_gc" '^removed: .*wtgc-feat-merged$' "gc removes the merged linked worktree"

[[ -d "$wt" ]] && {
  printf 'FAIL: merged worktree still present after gc\n'
  exit 1
}
assert_eq "$(git -C "$main" rev-parse -q --verify refs/heads/feat/merged || printf gone)" "gone" \
  "gc deletes the merged branch from the main checkout"
assert_eq "$(git -C "$main" worktree list | grep wtgc-feat-merged || true)" "" \
  "gc prunes the worktree entry from the main checkout"
for kept in "$wt_fresh" "$wt_access" "$wt_dirty" "$wt_unmerged" "$broken"; do
  [[ -d "$kept" ]] || {
    printf 'FAIL: %s was removed but is not a candidate\n' "$kept"
    exit 1
  }
done
printf 'ok: non-candidates survive gc\n'

printf 'all worktree-gc tests passed\n'
