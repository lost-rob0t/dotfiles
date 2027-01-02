#!/usr/bin/env bash
# Regression tests for scripts/check-kb-syntax.
#
# Forgejo #345: swipl -q -l .prolog/kb/index.pl -g halt can exit 0 while
# printing consult-time syntax errors.  The checker must fail on the captured
# error output itself, not just the process exit status.  Fixtures cover:
#   1. clean KB passes
#   2. unterminated quoted atom (writers.pl-class syntax error) fails
#   3. consult-time loader error fails despite a zero swipl exit status
#   4. dot-atom dict-syntax lint still fails
#
# Usage: tests/check-kb-syntax.sh

set -euo pipefail

repo_root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)

command -v swipl >/dev/null 2>&1 || {
    printf 'tests/check-kb-syntax: swipl not found\n' >&2
    exit 1
}

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

pass=0
fail_count=0

new_fixture() {
    local name=$1
    fixture="$work/$name"
    mkdir -p "$fixture/scripts" "$fixture/.prolog/kb"
    cp "$repo_root/scripts/check-kb-syntax" "$fixture/scripts/check-kb-syntax"
    cp "$repo_root/.prolog/kb_lint.pl" "$fixture/.prolog/kb_lint.pl"
    cat >"$fixture/.prolog/kb/index.pl" <<'PL'
:- consult("good").
PL
    cat >"$fixture/.prolog/kb/good.pl" <<'PL'
good_fact(ok).
PL
    : >"$fixture/.prolog/handoff.pl"
}

run_checker() {
    (cd "$fixture" && bash scripts/check-kb-syntax)
}

expect_ok() {
    local name=$1
    if run_checker >/dev/null 2>"$work/out"; then
        pass=$((pass + 1))
        printf 'ok   %s\n' "$name"
    else
        fail_count=$((fail_count + 1))
        printf 'FAIL %s (expected success)\n' "$name"
        sed 's/^/       /' "$work/out" >&2
    fi
}

expect_fail() {
    local name=$1
    if run_checker >"$work/out" 2>&1; then
        fail_count=$((fail_count + 1))
        printf 'FAIL %s (expected failure, got success)\n' "$name"
    else
        pass=$((pass + 1))
        printf 'ok   %s\n' "$name"
    fi
}

# 1. clean fixture
new_fixture clean
expect_ok "clean KB passes"

# 2. unescaped apostrophe terminates the quoted atom early (writers.pl bug)
new_fixture syntax-error
cat >"$fixture/.prolog/kb/good.pl" <<'PL'
good_fact(ok).
writer_bug(env,
    'emacsclient --eval does not forward the client environment: setenv's every variable').
PL
expect_fail "unterminated quoted atom fails"

# 3. consult-time error from the loader path (valid per-file terms, broken
# consult directive).  swipl can still exit 0 while printing ERROR.
new_fixture loader-error
cat >"$fixture/.prolog/kb/index.pl" <<'PL'
:- consult("missing_file").
PL
expect_fail "loader consult error fails"
if grep -q 'loader failed (exit 0)' "$work/out"; then
    pass=$((pass + 1))
    printf 'ok   loader gate rejects zero-exit ERROR output\n'
else
    fail_count=$((fail_count + 1))
    printf 'FAIL loader gate did not report zero-exit error\n' >&2
fi

# 4. unquoted dot atom parses as dict syntax and must still be rejected
new_fixture dot-atom
cat >"$fixture/.prolog/kb/good.pl" <<'PL'
good_fact(ok).
host(example.com).
PL
expect_fail "unquoted dot atom fails"

printf 'tests/check-kb-syntax: %d passed, %d failed\n' "$pass" "$fail_count"
[ "$fail_count" -eq 0 ]
