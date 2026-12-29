#!/usr/bin/env bash
# Regression tests for scripts/pdf2epub: builds a fixture tree (top-level and
# nested PDFs, a pre-existing EPUB, and a failing fixture via a fake
# ebook-convert) and asserts the real script's behavior.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
script="$repo_root/scripts/pdf2epub"

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

pass=0
fail=0

ok() {
  printf 'ok: %s\n' "$1"
  pass=$((pass + 1))
}

not_ok() {
  printf 'FAIL: %s\n' "$1" >&2
  fail=$((fail + 1))
}

# --- fake ebook-convert ─────────────────────────────────────────────────────
# Emulates calibre: writes a small EPUB for any PDF whose name does not
# contain "fail"; for "fail" PDFs it writes a partial EPUB, prints an error
# and exits 1 (like a crashed conversion).
mkdir -p "$tmp/bin"
cat >"$tmp/bin/ebook-convert" <<'FAKE'
#!/bin/sh
if [[ "$1" == *fail* ]]; then
  printf 'partial epub\n' >"$2"
  printf 'fake conversion error\n' >&2
  exit 1
fi
printf 'fake epub\n' >"$2"
FAKE
chmod +x "$tmp/bin/ebook-convert"

export PATH="$tmp/bin:$PATH"

# --- fixture ─────────────────────────────────────────────────────────────────
fixture="$tmp/fixture"
mkdir -p "$fixture/sub/deeper"
printf 'pdf one\n' >"$fixture/one.pdf"
printf 'pdf two\n' >"$fixture/sub/two.pdf"
printf 'pdf three\n' >"$fixture/sub/deeper/three.PDF"
printf 'pdf four\n' >"$fixture/sub/fail.pdf"
printf 'pdf five\n' >"$fixture/skip.pdf"
printf 'existing epub\n' >"$fixture/skip.epub"

# -- missing directory must be rejected with exit 2
if "$script" "$tmp/does-not-exist" 2>"$tmp/missing.err"; then
  not_ok "missing directory should exit 2"
else
  rc=$?
  if [[ "$rc" -eq 2 ]]; then ok "missing directory exits 2"
  else not_ok "missing directory exited with $rc"; fi
fi

# -- wrong arguments rejected with exit 2
if "$script" 2>"$tmp/noargs.err"; then
  not_ok "missing arguments should exit 2"
else
  rc=$?
  if [[ "$rc" -eq 2 ]]; then ok "missing arguments exit 2"
  else not_ok "missing arguments exited with $rc"; fi
fi

# -- recursive conversion, skipping the pre-existing epub, failing loudly
set +e
output="$("$script" "$fixture" 2>&1)"
rc=$?
set -e

if [[ "$rc" -ne 1 ]]; then
  not_ok "run with a failing conversion should exit 1 (got $rc)"
else
  ok "run with one failing conversion exits 1"
fi

assert_file() {
  if [[ -f "$1" ]]; then ok "$2"
  else not_ok "$2 (missing: $1)"; fi
}
assert_missing() {
  if [[ ! -e "$1" ]]; then ok "$2"
  else not_ok "$2 (unexpected: $1)"; fi
}
assert_line() {
  if grep -q "$2" <<<"$1"; then ok "$3"
  else not_ok "$3 (missing line matching: $2)"; fi
}

assert_file "$fixture/one.epub" "top-level PDF converted"
assert_file "$fixture/sub/two.epub" "nested PDF converted"
assert_file "$fixture/sub/deeper/three.epub" "uppercase-extension PDF converted with .epub output"
assert_line "$output" "skip:" "existing .epub skipped"
assert_file "$fixture/skip.epub" "existing .epub left untouched"
assert_missing "$fixture/sub/fail.epub" "failed conversion removed partial .epub"
assert_line "$output" "failed:" "failure reported in output"
assert_line "$output" "3 converted, 1 skipped, 1 failed" "summary counts matches fixture"

# -- --force overwrites the existing epub and re-converts successful files
set +e
output="$("$script" --force "$fixture" 2>&1)"
rc=$?
set -e
if [[ "$rc" -eq 1 ]]; then ok "--force run with one failure exits 1"
else not_ok "--force run exited with $rc"; fi

if [[ -f "$fixture/one.epub" ]] && grep -q 'fake epub' "$fixture/one.epub"; then
  ok "--force re-converted top-level PDF"
else not_ok "--force re-converted top-level PDF"; fi

if grep -q 'fake epub' "$fixture/skip.epub"; then
  ok "--force overwrote the pre-existing .epub"
else not_ok "--force overwrote the pre-existing .epub"; fi

# -- empty directory exits 0
mkdir -p "$tmp/empty"
output="$("$script" "$tmp/empty")"
if [[ "$output" == *"0 converted, 0 skipped, 0 failed"* ]]; then
  ok "empty directory exits 0"
else
  not_ok "empty directory output: $output"
fi

printf '\n%d passed, %d failed\n' "$pass" "$fail"
[[ "$fail" -eq 0 ]]
