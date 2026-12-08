#!/usr/bin/env bash
# kb-roam-session chain test: opencode-session-to-org + kb-roam-cli-session-sync.
#
# Drives the real scripts against a fake `opencode` CLI (serving fixture
# export JSON) and a throwaway KB_ROAM_ROOT, asserting:
#   * deterministic per-session path and audited metadata,
#   * in-place update on a second run (ID/AI_TAG preserved, transcript grows),
#   * empty sessions are skipped,
#   * --sanitize switches the export mode and provenance.
set -Eeuo pipefail

ROOT=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
TMP=$(mktemp -d)
trap 'rm -rf -- "$TMP"' EXIT

# The audited writer runs inside the shared Emacs daemon and forms setenv
# KB_ROAM_* server-side; reset the daemon env so tests leave no residue.
reset_emacs_env() {
  if emacsclient --eval t >/dev/null 2>&1; then
    emacsclient --eval '(progn (setenv "KB_ROAM_ROOT" nil)
(setenv "KB_ROAM_PUBLISH_ROOT" nil)
(setenv "KB_ROAM_MANIFEST" nil) t)' >/dev/null 2>&1 || true
  fi
}
trap 'reset_emacs_env; rm -rf -- "$TMP"' EXIT

export HOME="$TMP/home"
export XDG_CACHE_HOME="$TMP/cache"
export KB_ROAM_ROOT="$TMP/notes"
export KB_ROAM_ELISP="$ROOT/lisp/wiki/kb-roam.el"
mkdir -p "$HOME" "$KB_ROAM_ROOT" "$TMP/bin"

fail() {
  printf 'FAIL: %s\n' "$*"
  exit 1
}

fixture() { # fixture <updated-ms> <extra messages JSON...>
  local updated=$1
  shift
  {
    printf '%s\n' '{
  "info": {"id": "ses_fixture", "title": "Chain test session",
    "agent": "build",
    "model": {"providerID": "zai-coding-plan", "id": "glm-test"},
    "cost": 42,
    "time": {"created": 1796697000000, "updated": '"$updated"'},
    "location": {"directory": "/home/unseen/.dotfiles"}},
  "messages": [
    {"id": "m1", "type": "user", "time": {"created": 1796697000000},
     "text": "Fix the flux capacitor\n** org heading probe\n#+org probe", "files": []},
    {"id": "m2", "type": "assistant", "agent": "build",
     "model": {"providerID": "zai-coding-plan", "id": "glm-test"},
     "time": {"created": 1796697060000},
     "content": [
       {"type": "reasoning", "text": "SECRET-REASONING-CHAIN"},
       {"type": "text", "text": "Reading the KB first."},
       {"type": "tool", "name": "shell",
        "state": {"status": "completed", "input": {"command": "swipl -q check"}}}]}'
    # extra messages passed as pre-serialized JSON array elements
    local extra
    for extra in "$@"; do printf ',\n%s\n' "$extra"; done
    printf '%s\n' ']}'
  } >"$TMP/export.json"
}

# Fake opencode CLI: serves the fixture as export output, records the mode.
cat >"$TMP/bin/opencode" <<EOF
#!/usr/bin/env bash
printf '%s\n' "\$*" >>"$TMP/opencode-calls.log"
if [[ "\$*" == *"list"* ]]; then
  printf '[{"id": "ses_fixture"}]\n'
  exit 0
fi
if [[ "\$*" == *"--sanitize"* ]]; then
  sed -e 's/Fix the flux capacitor/[redacted:text:m1]/' -e 's/Reading the KB first./[redacted:text:m2]/' "$TMP/export.json"
else
  cat "$TMP/export.json"
fi
EOF
chmod 755 "$TMP/bin/opencode"
export PATH="$TMP/bin:$PATH"

DOC="$KB_ROAM_ROOT/ai/sessions/2026/12/20261207-ses_fixture.org"

# --- 1. first sync creates the audited document ---------------------------
fixture 1796700000000
out=$(bash "$ROOT/scripts/opencode-session-to-org" ses_fixture)
[[ "$out" == "$DOC" ]] || fail "first sync printed $out, expected $DOC"
[[ -f "$DOC" ]] || fail "document missing at $DOC"
grep -q '^:ID: ses_fixture$' "$DOC" || fail "session id as org ID"
grep -q '^#+AI_GENERATED: t$' "$DOC" || fail "AI provenance missing"
grep -q '^#+ROAM_VISIBILITY: private$' "$DOC" || fail "private by default"
grep -q '^#+ROAM_KIND: session$' "$DOC" || fail "session kind missing"
grep -q '^#+FILETAGS: :ai:ai_[a-z0-9]*:opencode:session:' "$DOC" || fail "filetags wrong"
grep -q '^:TURNS: 1$' "$DOC" || fail "turn count missing"
grep -q '^:PROJECT: /home/unseen/.dotfiles$' "$DOC" || fail "project property missing"
grep -q 'Fix the flux capacitor' "$DOC" || fail "raw user text missing"
grep -q ',\*\* org heading probe' "$DOC" || fail "org heading not comma-escaped"
grep -q ',#+org probe' "$DOC" || fail "org keyword not comma-escaped"
grep -q 'swipl -q check' "$DOC" || fail "tool call missing"
grep -q 'SECRET-REASONING-CHAIN' "$DOC" && fail "reasoning leaked into transcript"
ai_tag=$(sed -n 's/^#+AI_TAG: //p' "$DOC")

# --- 2. second sync updates in place --------------------------------------
fixture 1796703000000 \
  '{"id": "m3", "type": "user", "time": {"created": 1796702000000},
      "text": "Now write the KB entry.", "files": []}' \
  '{"id": "m4", "type": "assistant", "agent": "build",
      "model": {"providerID": "zai-coding-plan", "id": "glm-test"},
      "time": {"created": 1796702060000},
      "content": [{"type": "text", "text": "Recorded to the project KB."}]}'
out2=$(bash "$ROOT/scripts/opencode-session-to-org" ses_fixture)
[[ "$out2" == "$DOC" ]] || fail "second sync printed $out2, expected $DOC"
[[ $(grep -c '^:ID: ses_fixture$' "$DOC") -eq 1 ]] || fail "duplicate ID after update"
grep -q "^#+AI_TAG: $ai_tag\$" "$DOC" || fail "AI tag changed on update"
grep -q '^:TURNS: 2$' "$DOC" || fail "turn count not updated"
grep -q '^:UPDATED: \[2026-12-07' "$DOC" || fail "updated stamp missing"
grep -q 'Now write the KB entry.' "$DOC" || fail "new turn missing after update"
[[ $(grep -c '^#+SOURCE: opencode-session:ses_fixture$' "$DOC") -eq 1 ]] || fail "source line duplicated"

# --- 3. empty sessions are skipped ----------------------------------------
printf '%s\n' '{"info": {"id": "ses_empty", "time": {"created": 1796697000000}},
  "messages": [{"id": "x", "type": "assistant", "content": []}]}' >"$TMP/export.json"
out3=$(bash "$ROOT/scripts/opencode-session-to-org" ses_empty)
[[ "$out3" == *"nothing to serialize"* ]] || fail "empty session not skipped: $out3"
[[ ! -e "$KB_ROAM_ROOT/ai/sessions/2026/12/20261207-ses_empty.org" ]] || fail "empty session wrote a file"

# --- 4. --sanitize redacts and records provenance --------------------------
fixture 1796700000000
out4=$(bash "$ROOT/scripts/opencode-session-to-org" ses_fixture --sanitize)
[[ "$out4" == "$DOC" ]] || fail "sanitize sync printed $out4"
grep -q '\[redacted:text:m1\]' "$DOC" || fail "sanitize did not redact"
! grep -q 'Fix the flux capacitor' "$DOC" || fail "sanitize kept raw text"
grep -q '^#+SOURCE: opencode-session:ses_fixture; opencode-session:ses_fixture (sanitized export)$' "$DOC" || fail "sanitize provenance missing: $(grep '^#+SOURCE:' "$DOC")"

printf 'kb-roam-session chain test: all assertions passed\n'
