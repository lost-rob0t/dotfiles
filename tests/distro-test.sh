#!/usr/bin/env bash
# End-to-end tests for the distro release-engineering system.
#
# Runs every scenario against a throwaway sandbox checkout (DISTRO_ROOT)
# so the real repository's issues.org / VERSION are never touched:
#   1.  human intake: feat/bug one-liners land in the Inbox
#   2.  triage assigns ISSUE ids and moves entries to Tracked
#   3.  sync compiles issues.org into Prolog facts (example fences ignored)
#   4.  status/next report correctly, priority order respected
#   5.  claim/done/drop transitions + dep facts
#   6.  release gate refuses: open issues, missing evidence, quorum,
#       standing reject, stale votes/attacks
#   7.  evidence records only on real command execution
#   8.  votes are epoch-stamped; council quorum satisfied by distinct agents
#   9.  attack suite green at current epoch satisfies the gate
#   10. release: VERSION bump, archive of done entries, journal reset,
#       issues.org no longer tracks released requirements, changelog written
#   11. next cycle defaults to the following minor milestone
#   12. triage/claim preserve the Tracked section documentation preamble
#   13. symlinked checkout: one engine identity, one epoch (ISSUE-0003)
#   14. worktree-first guard: mutations re-exec into a per-agent worktree (ISSUE-0019)
#   15. ship: push + PR ensure + merge-on-green with refusals (ISSUE-0020)
#
# Usage: tests/distro-test.sh   (requires swipl and python3 on PATH)

set -euo pipefail

repo_root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
distro="$repo_root/scripts/distro"

command -v swipl >/dev/null 2>&1 || {
    printf 'tests/distro-test: swipl not found, skipping\n' >&2
    exit 0
}
command -v python3 >/dev/null 2>&1 || {
    printf 'tests/distro-test: python3 not found, skipping\n' >&2
    exit 0
}

pass=0
fail=0

ok() {
    pass=$((pass + 1))
    printf 'ok %d - %s\n' "$pass" "$1"
}

expect_fail() { # desc cmd...
    local desc="$1"; shift
    if "$@" >/dev/null 2>&1; then
        printf 'not ok - %s (command unexpectedly succeeded)\n' "$desc" >&2
        exit 1
    fi
    pass=$((pass + 1))
    printf 'ok %d - %s\n' "$pass" "$desc"
}

expect_output() { # desc expected cmd...
    local desc="$1" expected="$2"; shift 2
    local out
    out="$("$@" 2>/dev/null)"
    if [[ "$out" != *"$expected"* ]]; then
        printf 'not ok - %s\n  expected output containing: %s\n  actual: %s\n' \
            "$desc" "$expected" "$out" >&2
        exit 1
    fi
    pass=$((pass + 1))
    printf 'ok %d - %s\n' "$pass" "$desc"
}

# --- sandbox -----------------------------------------------------------------
sandbox=$(mktemp -d /tmp/opencode/distro-test.XXXXXX)
trap 'rm -rf "$sandbox"' EXIT
mkdir -p "$sandbox/scripts" "$sandbox/distro/engine" "$sandbox/tests" "$sandbox/docs"
cp "$distro" "$sandbox/scripts/distro"
cp -r "$repo_root/distro/engine/." "$sandbox/distro/engine/"
printf '0.1.0\n' > "$sandbox/distro/VERSION"
# Sandbox attack suite: cheap green commands; the real suite is repo policy.
cat > "$sandbox/distro/config.pl" <<'EOF'
council_quorum(2).
attack_step('true').
attack_step('bash -c "exit 0"').
EOF
cat > "$sandbox/issues.org" <<'EOF'
#+title: issues

* Inbox

* Tracked
EOF

run() { DISTRO_ROOT="$sandbox" "$distro" "$@"; }
run_ok() { DISTRO_ROOT="$sandbox" "$distro" "$@" >/dev/null; }

# --- 1. human intake ----------------------------------------------------------
run_ok feat "add a lock screen keybind"
run_ok bug "git-sync races the qtile reload" --severity high
grep -q '^\*\* FEAT: add a lock screen keybind$' "$sandbox/issues.org" \
    && ok "feat one-liner filed to Inbox"
grep -q '^\*\* BUG: git-sync races the qtile reload$' "$sandbox/issues.org" \
    && ok "bug one-liner filed to Inbox"

# --- 2. triage ----------------------------------------------------------------
out=$(run triage)
[[ "$out" == *"ISSUE-0001"* && "$out" == *"ISSUE-0002"* ]] && ok "triage assigns ids"
grep -q 'MILESTONE: 0.2.0' "$sandbox/issues.org" && ok "default milestone is next minor"
[[ ! "$(sed -n '/^\* Inbox/,/^\* Tracked/p' "$sandbox/issues.org")" =~ FEAT ]] \
    && ok "inbox drained after triage"

# --- 3. sync + fences ---------------------------------------------------------
cat >> "$sandbox/issues.org" <<'EOF'

Example doc fence that must never become an issue:

#+begin_example
** ISSUE-9999: not a real issue
#+end_example
EOF
run_ok sync
[[ ! -f "$sandbox/distro/state/facts.pl" ]] || \
    grep -q "ISSUE-9999" "$sandbox/distro/state/facts.pl" && {
        printf 'not ok - example fence leaked into facts\n' >&2
        exit 1
    }
ok "sync ignores #+begin_example fences"

# --- 4. status / next ---------------------------------------------------------
expect_output "status shows open issues" "milestone 0.2.0: 2 open, 0 done" run status
expect_output "next picks high severity first" "ISSUE-0002" run next

# --- 5. transitions and deps ---------------------------------------------------
run_ok claim ISSUE-0002 --agent agent-a
grep -q 'CLAIMED_BY: agent-a' "$sandbox/issues.org" && ok "claim records agent"
run_ok dep ISSUE-0001 ISSUE-0002
expect_output "done without evidence still gates later" "ISSUE-0001 done" run done ISSUE-0001
run_ok verify ISSUE-0001 -- true
out=$(run verify ISSUE-0001 -- false 2>&1) && {
    printf 'not ok - verify accepted a failing command\n' >&2
    exit 1
}
grep -q "evidence('ISSUE-0001', 'false', 1," "$sandbox/distro/state/journal.pl" \
    && ok "failing verify records failing evidence"

# --- 12. tracked section documentation survives rewrites ----------------------
sandbox2=$(mktemp -d /tmp/opencode/distro-test2.XXXXXX)
trap 'rm -rf "$sandbox2"' EXIT
mkdir -p "$sandbox2/scripts" "$sandbox2/distro/engine"
cp "$distro" "$sandbox2/scripts/distro"
cp -r "$repo_root/distro/engine/." "$sandbox2/distro/engine/"
printf '0.1.0\n' > "$sandbox2/distro/VERSION"
cat > "$sandbox2/issues.org" <<'EOF'
#+title: issues

* Inbox

* Tracked

Structured requirement records, written and maintained by =distro=
subcommands and agents.  This documentation block must survive triage
and claim rewrites of the tracked entries.

#+begin_example
** ISSUE-0001: format example, never a real entry
:PROPERTIES:
:STATUS: open
:END:
#+end_example
EOF
run2() { DISTRO_ROOT="$sandbox2" "$distro" "$@"; }
run2_ok() { DISTRO_ROOT="$sandbox2" "$distro" "$@" >/dev/null; }
run2_ok feat "documented preamble survives"
run2_ok triage
run2_ok claim ISSUE-0001 --agent agent-doc
grep -q 'must survive triage' "$sandbox2/issues.org" \
    && grep -q 'CLAIMED_BY: agent-doc' "$sandbox2/issues.org" \
    || {
        printf 'not ok - claim/triage drops the Tracked documentation preamble\n' >&2
        exit 1
    }
ok "claim preserves the Tracked documentation preamble"

# --- 6. gate refusals ----------------------------------------------------------
run_ok done ISSUE-0002
run_ok verify ISSUE-0002 -- true
expect_fail "release refused: no council votes" run release --yes
run_ok vote approve "ship it" --councilor councilor-1
expect_fail "release refused: quorum unmet" run release --yes
run_ok vote reject "attack found a race" --councilor councilor-2
expect_fail "release refused: standing reject" run release --yes
run_ok vote approve "rechecked, fine now" --councilor councilor-2
expect_fail "release refused: attack suite stale" run release --yes

# --- 7. stale votes: issues.org changes after voting ---------------------------
run_ok bug "one more thing"
run_ok triage >/dev/null   # ISSUE-0003 now tracked, epoch moved
out=$(run status 2>&1)
[[ "$out" == *"stale_votes"* ]] && ok "votes go stale when issues.org changes"
# undo: drop the extra issue and the stale state resets to quorum/attack gates
run_ok drop ISSUE-0003 "test helper"
# the drop moved the epoch, so the council re-votes on the final tracked state
run_ok vote approve "re-vote on final state" --councilor councilor-1
run_ok vote approve "re-vote on final state" --councilor councilor-2

# --- 8. attack -----------------------------------------------------------------
run_ok attack
expect_output "attack greens the gate" "attack ok" run attack

# --- 9. release ----------------------------------------------------------------
out=$(run release --yes)
[[ "$out" == *"released v0.2.0"* ]] && ok "release bumps to milestone version"
[[ "$(cat "$sandbox/distro/VERSION")" == "0.2.0" ]] && ok "VERSION updated"
[[ ! "$(cat "$sandbox/issues.org")" =~ ISSUE-0001 ]] \
    && ok "released requirements no longer tracked"
grep -q "ISSUE-0001" "$sandbox/distro/archive/v0.2.0.org" \
    && ok "requirements archived"
grep -q "release('0.2.0', '0.1.0'" "$sandbox/distro/archive/releases.pl" \
    && ok "durable release record kept"
grep -q "v0.2.0" "$sandbox/distro/CHANGELOG.org" && ok "changelog written"
out=$(run status 2>&1)
[[ "$out" == *"no tracked issues"* ]] && ok "fresh cycle after release"

# --- 10. next cycle ------------------------------------------------------------
run_ok feat "next cycle feature"
run_ok triage >/dev/null
expect_output "next milestone follows the release" "MILESTONE: 0.3.0" \
    grep "MILESTONE" "$sandbox/issues.org"

# --- 13. symlinked checkout identity (ISSUE-0003) ------------------------------
sandbox3=$(mktemp -d /tmp/opencode/distro-test3.XXXXXX)
trap 'rm -rf "$sandbox3" "$sandbox3-link"' EXIT
mkdir -p "$sandbox3/scripts" "$sandbox3/distro/engine"
cp "$distro" "$sandbox3/scripts/distro"
cp -r "$repo_root/distro/engine/." "$sandbox3/distro/engine/"
printf '0.1.0\n' > "$sandbox3/distro/VERSION"
printf '#+title: issues\n\n* Inbox\n\n* Tracked\n' > "$sandbox3/issues.org"
printf 'council_quorum(2).\n' > "$sandbox3/distro/config.pl"
ln -s "$sandbox3" "$sandbox3-link"
DISTRO_ROOT="$sandbox3" "$distro" sync >/dev/null
ep_real=$(cd "$sandbox3" && swipl -q -t halt -s "$sandbox3/distro/engine/engine.pl" -g 'epoch(E), format("~w", [E])')
ep_link=$(cd "$sandbox3-link" && swipl -q -t halt -s "$sandbox3-link/distro/engine/engine.pl" -g 'epoch(E), format("~w", [E])')
if [[ -n "$ep_real" && "$ep_real" == "$ep_link" ]]; then
    ok "engine epoch identical via symlinked and real paths"
else
    printf 'not ok - engine identity diverges on symlinked checkouts (%s vs %s)\n' "$ep_real" "$ep_link" >&2
    exit 1
fi
r_real=$(cd "$sandbox3" && swipl -q -t halt -s "$sandbox3/distro/engine/engine.pl" -g 'distro_root(R), format("~w", [R])')
r_link=$(cd "$sandbox3-link" && swipl -q -t halt -s "$sandbox3-link/distro/engine/engine.pl" -g 'distro_root(R), format("~w", [R])')
[[ -n "$r_real" && "$r_real" == "$r_link" ]] && ok "distro_root canonical across entry paths"

# --- 14. worktree-first guard (ISSUE-0019) -------------------------------------
sandbox4=$(mktemp -d /tmp/opencode/distro-test4.XXXXXX)
trap 'rm -rf "$sandbox4" "$sandbox4-wtroot"' EXIT
mkdir -p "$sandbox4/scripts" "$sandbox4/distro/engine" "$sandbox4-wtroot"
cp "$distro" "$sandbox4/scripts/distro"
cp "$repo_root/scripts/distro-worktree" "$sandbox4/scripts/distro-worktree"
chmod +x "$sandbox4/scripts/distro-worktree"
cp -r "$repo_root/distro/engine/." "$sandbox4/distro/engine/"
printf '0.1.0\n' > "$sandbox4/distro/VERSION"
printf 'council_quorum(2).\n' > "$sandbox4/distro/config.pl"
printf '#+title: issues\n\n* Inbox\n\n* Tracked\n' > "$sandbox4/issues.org"
(cd "$sandbox4" && git init -q -b master . && git config user.email t@t \
    && git config user.name t && git add -A && git commit -qm init)
export GIT_WORKTREE_ROOT="$sandbox4-wtroot" DISTRO_AGENT=test-agent
slug4=$(basename "$sandbox4" | tr '[:upper:]' '[:lower:]' | tr -cs 'a-z0-9' '-' | sed 's/-*$//')
wt4="$sandbox4-wtroot/$slug4-distro-test-agent"
out=$(DISTRO_ROOT="$sandbox4" "$distro" feat "guarded intake" 2>&1)
if [[ "$out" == *"read-only for agents"* && "$out" == *"working in"* ]]; then
    ok "mutation at the primary announces the worktree re-exec"
else
    printf 'not ok - guard did not announce: %s\n' "$out" >&2
    exit 1
fi
if grep -q 'FEAT: guarded intake' "$wt4/issues.org" \
    && ! grep -q 'FEAT: guarded intake' "$sandbox4/issues.org"; then
    ok "mutation landed in the worktree, primary untouched"
else
    printf 'not ok - mutation missed the worktree\n' >&2
    exit 1
fi
DISTRO_ROOT="$sandbox4" "$distro" triage >/dev/null
count4=$(git -C "$sandbox4" worktree list --porcelain | grep -cF "worktree $wt4" || true)
[[ "$count4" -eq 1 ]] && ok "per-agent worktree is reused, not duplicated"
out=$(DISTRO_ROOT="$sandbox4" "$distro" status 2>&1)
[[ "$out" != *"read-only for agents"* ]] && ok "read-only commands stay at the primary"
out=$(DISTRO_ROOT="$sandbox4" DISTRO_GUARD=off "$distro" feat "unguarded intake" 2>&1)
grep -q 'FEAT: unguarded intake' "$sandbox4/issues.org" \
    && ok "DISTRO_GUARD=off opts out explicitly"

# --- 15. ship: push + PR ensure + merge-on-green (ISSUE-0020) -------------------
sandbox5=$(mktemp -d /tmp/opencode/distro-test5.XXXXXX)
trap 'rm -rf "$sandbox5" "$sandbox5-wtroot" "$sandbox5-bin" "$sandbox5-origin" "$sandbox5-mt" "$sandbox5-mt2"' EXIT
mkdir -p "$sandbox5/scripts" "$sandbox5/distro/engine" "$sandbox5-bin" "$sandbox5-wtroot"
cp "$distro" "$sandbox5/scripts/distro"
cp "$repo_root/scripts/distro-worktree" "$sandbox5/scripts/distro-worktree"
chmod +x "$sandbox5/scripts/distro-worktree"
cp -r "$repo_root/distro/engine/." "$sandbox5/distro/engine/"
printf '0.1.0\n' > "$sandbox5/distro/VERSION"
printf '#+title: issues\n\n* Inbox\n\n* Tracked\n' > "$sandbox5/issues.org"
(cd "$sandbox5" && git init -q -b master . && git config user.email t@t \
    && git config user.name t && git add -A && git commit -qm init)
git init -q --bare "$sandbox5-origin"
git -C "$sandbox5" remote add origin "$sandbox5-origin"
git -C "$sandbox5" push -q origin master
cat > "$sandbox5-bin/tea" <<'EOF'
#!/usr/bin/env bash
state="$(dirname "$0")/tea-head"
if [[ "$1 $2" == "pr ls" ]]; then
  if [[ -f "$state" ]]; then
    printf '[{"index": "42", "head": "%s", "state": "open"}]\n' "$(cat "$state")"
  else
    echo '[]'
  fi
  exit 0
fi
if [[ "$1 $2" == "pr create" ]]; then
  prev=""
  for a in "$@"; do
    [[ "$prev" == "--head" ]] && printf '%s' "$a" > "$state"
    prev="$a"
  done
  exit 0
fi
exit 0
EOF
cat > "$sandbox5-bin/merge-on-green" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$(dirname "$0")/mog-calls"
EOF
chmod +x "$sandbox5-bin/tea" "$sandbox5-bin/merge-on-green"
export PATH="$sandbox5-bin:$PATH" GIT_WORKTREE_ROOT="$sandbox5-wtroot" DISTRO_AGENT=test-agent
expect_fail "ship refused at the primary checkout" \
    env DISTRO_ROOT="$sandbox5" "$distro" ship --yes
git -C "$sandbox5" checkout -q -b dev
git -C "$sandbox5" worktree add "$sandbox5-mt" master >/dev/null
expect_fail "ship refused on the master branch" \
    env DISTRO_ROOT="$sandbox5-mt" "$distro" ship --yes
git -C "$sandbox5" worktree add --detach "$sandbox5-mt2" >/dev/null
expect_fail "ship refused on detached HEAD" \
    env DISTRO_ROOT="$sandbox5-mt2" "$distro" ship --yes
out=$(DISTRO_ROOT="$sandbox5" "$distro" feat "ship me" 2>&1)
slug5=$(basename "$sandbox5" | tr '[:upper:]' '[:lower:]' | tr -cs 'a-z0-9' '-' | sed 's/-*$//')
wt5="$sandbox5-wtroot/$slug5-distro-test-agent"
(cd "$wt5" && git config user.email t@t && git config user.name t \
    && git add -A && git commit -qm "ship me")
out=$(cd "$wt5" && DISTRO_ROOT="$wt5" "$distro" ship --yes 2>&1)
if [[ "$out" == *"PR 42"* ]]; then
    ok "ship pushes and hands the PR to merge-on-green"
else
    printf 'not ok - ship output missing PR: %s\n' "$out" >&2
    exit 1
fi
git -C "$wt5" fetch -q origin
git -C "$wt5" rev-parse -q --verify origin/distro/test-agent >/dev/null \
    && ok "ship pushed the exact branch to origin"
grep -q '42$' "$sandbox5-bin/mog-calls" && ok "merge-on-green received the PR index"

printf '\ndistro-test: %d passed, %d failed\n' "$pass" "$fail"
[[ $fail -eq 0 ]]
