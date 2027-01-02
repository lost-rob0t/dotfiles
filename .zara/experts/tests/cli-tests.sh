#!/usr/bin/env bash
# Model-free CLI contract tests for the canonical zara-expert interface.
# Runs against the repo-local script by default, or ZARA_EXPERT_BIN (used by
# the Nix packaged CLI check).
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
EXPERTS_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
ZARA_EXPERT="${ZARA_EXPERT_BIN:-$EXPERTS_DIR/bin/zara-expert}"
export NO_COLOR=1

fail() {
  printf 'zara-expert-cli: %s\n' "$*" >&2
  exit 1
}

contains() {
  local haystack="$1" needle="$2" message="$3"
  grep -Fq -- "$needle" <<<"$haystack" || fail "$message"
}

[[ -x "$ZARA_EXPERT" ]] || fail "not executable: $ZARA_EXPERT"

help_out="$("$ZARA_EXPERT" help)"
for token in packs list facts query repl test diagnose; do
  contains "$help_out" "$token" "help missing $token"
done
"$ZARA_EXPERT" --help >/dev/null || fail "--help failed"
"$ZARA_EXPERT" -h >/dev/null || fail "-h failed"

packs="$("$ZARA_EXPERT" packs)"
for pack in quasar-ui git bluetooth-audio style; do
  grep -qxF "$pack" <<<"$packs" || fail "packs missing $pack"
done
! grep -qxF "bin" <<<"$packs" || fail "packs must exclude bin"
! grep -qxF "dotfiles_expert" <<<"$packs" || fail "packs must exclude legacy dotfiles_expert"
[[ "$packs" == "$(printf '%s\n' "$packs" | LC_ALL=C sort)" ]] || fail "packs output is not sorted"

list_out="$("$ZARA_EXPERT" list)"
contains "$list_out" "quasar-ui" "list missing quasar-ui"
contains "$list_out" "Quasar UI" "list missing README summary"
grep -Eq '^bluetooth-audio .*\[.*probes' <<<"$list_out" || fail "list missing probe metadata"

facts_out="$("$ZARA_EXPERT" facts bluetooth-audio)"
contains "$facts_out" "codec=" "facts missing codec"
if "$ZARA_EXPERT" facts quasar-ui >/dev/null 2>&1; then
  fail "facts on pack without probes.sh should fail"
fi

diag_out="$("$ZARA_EXPERT" diagnose quasar-ui surface=graph menu_opens_on_context_click=true item_press_unmounts_menu=true)"
contains "$diag_out" "hypothesis: pointerdown_close_guard_unexempted" "diagnose missing hypothesis"
contains "$diag_out" "next probe: grep_close_guards_for_menu_class_exemption" "diagnose missing probe"
status=0
"$ZARA_EXPERT" diagnose quasar-ui surface=graph >/dev/null 2>&1 || status=$?
[[ "$status" -eq 1 ]] || fail "diagnose no-hypothesis status was $status, expected 1"
status=0
"$ZARA_EXPERT" diagnose git foo=bar >/dev/null 2>&1 || status=$?
[[ "$status" -eq 2 ]] || fail "diagnose unsupported status was $status, expected 2"
sysadmin_diag="$("$ZARA_EXPERT" diagnose sysadmin service_active=false service_result=failed 2>/dev/null)"
contains "$sysadmin_diag" "hypothesis: service_failed" "sysadmin diagnose missing hypothesis"
contains "$sysadmin_diag" "next probe: inspect_recent_journal" "sysadmin diagnose missing next_diagnostic fallback"

query_out="$("$ZARA_EXPERT" query git 'destructive(X)')"
contains "$query_out" "X = reset_hard" "query missing reset_hard"
contains "$query_out" "X = force_push" "query missing force_push"
query_effect="$("$ZARA_EXPERT" query git 'git_effect(fetch, W, I, R, N, H)')"
contains "$query_effect" "W = none, I = none, R = write, N = true, H = false" "query bindings wrong"
status=0
"$ZARA_EXPERT" query git 'destructive(no_such_action)' >/dev/null 2>&1 || status=$?
[[ "$status" -eq 1 ]] || fail "failed query status was $status, expected 1"
status=0
"$ZARA_EXPERT" query git 'this is not a goal' >/dev/null 2>&1 || status=$?
[[ "$status" -eq 2 ]] || fail "invalid query status was $status, expected 2"

test_git_out="$("$ZARA_EXPERT" test git 2>&1)" || {
  printf '%s\n' "$test_git_out" >&2
  fail "test git failed"
}
test_all_out="$("$ZARA_EXPERT" test 2>&1)" || {
  printf '%s\n' "$test_all_out" >&2
  fail "test (all) failed"
}
grep -Eq 'tests: [0-9]+ pack\(s\) green' <<<"$test_all_out" || fail "test all summary mismatch"

repl_out="$(printf 'observe surface=graph menu_opens_on_context_click=true item_press_unmounts_menu=true\nfacts\ndiagnose\nreset\nquit\n' | "$ZARA_EXPERT" repl quasar-ui)"
contains "$repl_out" "active pack: quasar-ui" "repl banner missing active pack"
contains "$repl_out" "observed surface = graph" "repl observe missing output"
contains "$repl_out" "item_press_unmounts_menu = true" "repl facts missing observation"
contains "$repl_out" "hypothesis: pointerdown_close_guard_unexempted" "repl diagnose missing hypothesis"
contains "$repl_out" "facts reset" "repl reset missing output"
contains "$repl_out" "bye" "repl quit missing bye"

repl_switch="$(printf 'use git\nquery destructive(X)\nhelp\nquit\n' | "$ZARA_EXPERT" repl)"
contains "$repl_switch" "using git" "repl use missing output"
contains "$repl_switch" "X = reset_hard" "repl query missing binding"
contains "$repl_switch" "REPL commands:" "repl help missing output"
"$ZARA_EXPERT" repl </dev/null >/dev/null || fail "repl EOF should exit 0"
if printf 'quit\n' | "$ZARA_EXPERT" repl | grep -q $'\033'; then
  fail "NO_COLOR still emitted ANSI escapes"
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
(
  cd "$work"
  "$ZARA_EXPERT" define demo-pack symptom >/dev/null
)
for file in \
  .zara/experts/demo-pack/kb/expert.pl \
  .zara/experts/demo-pack/tests/expert-tests.pl \
  .zara/experts/demo-pack/probes.sh; do
  [[ -f "$work/$file" ]] || fail "define missing $file"
done
scaffold_test_out="$(
  cd "$work/.zara/experts/demo-pack"
  swipl -q -t halt -g "(run_tests -> halt(0) ; halt(1))" tests/expert-tests.pl 2>&1
)" || {
  printf '%s\n' "$scaffold_test_out" >&2
  fail "scaffolded pack tests failed"
}

printf 'zara-expert-cli: ok\n'
