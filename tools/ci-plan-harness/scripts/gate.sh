#!/usr/bin/env bash
# Local CI gate for the symbolic-ai-multi-objective CI plan harness.
# Every step is a real executable check; the final verdict requires all of them.
set -uo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$DIR"
FAILS=0

LMDB_DIR="${LMDB_LIB_DIR:-$(ls -d /nix/store/*-lmdb-*/lib 2>/dev/null | sort -V | tail -n 1 || true)}"
if [[ -z "$LMDB_DIR" || ! -e "$LMDB_DIR/liblmdb.so" ]]; then
  echo "FAIL  lmdb shared library not found (set LMDB_LIB_DIR)" >&2
  exit 2
fi
export LD_LIBRARY_PATH="$LMDB_DIR${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
echo "INFO  lmdb_lib=$LMDB_DIR"
echo "INFO  sbcl=$(sbcl --version | head -n1)"
echo "INFO  swipl=$(swipl --version | head -n1)"

TMP="$(mktemp -d /tmp/opencode/ci-harness-gate.XXXXXX)"
cleanup() {
  python3 -c 'import shutil,sys; shutil.rmtree(sys.argv[1], ignore_errors=True)' "$TMP"
}
trap cleanup EXIT
mkdir -p "$TMP/work"

# 1. Lisp unit/integration suite (Tek9 KB, LISA rules, multi-objective, 100k KB,
#    Prolog harness typed plans, execution gate).
echo "== main Lisp tests =="
set +e
timeout 300 sbcl --script tests/run-tests.lisp 2>&1 | tee "$TMP/tests.log"
TEST_RC=${PIPESTATUS[0]}
set -e
if [[ "$TEST_RC" -eq 0 ]]; then echo "PASS  lisp test suite exit 0"; else echo "FAIL  lisp test suite rc=$TEST_RC"; FAILS=$((FAILS+1)); fi
if python3 tests/check-test-log.py "$TMP/tests.log" "$TEST_RC" 125 11; then
  echo "PASS  independent test-log verification"
else
  echo "FAIL  independent test-log verification"
  FAILS=$((FAILS+1))
fi

# 2. Cross-process Tek9/LMDB persistence: writer process then reader process.
echo "== cross-process persistence =="
set +e
PERSIST_MODE=write PERSIST_PATH="$TMP/persist-kb" PERSIST_WORKDIR="$TMP/work/" \
  timeout 120 sbcl --script tests/persist-roundtrip.lisp 2>&1 | tee "$TMP/persist-write.log"
WRITE_RC=${PIPESTATUS[0]}
PERSIST_MODE=read PERSIST_PATH="$TMP/persist-kb" PERSIST_WORKDIR="$TMP/work/" \
  timeout 120 sbcl --script tests/persist-roundtrip.lisp 2>&1 | tee "$TMP/persist-read.log"
READ_RC=${PIPESTATUS[0]}
set -e
if [[ "$WRITE_RC" -eq 0 ]] && grep -q '^PERSIST_WRITE ok facts=5$' "$TMP/persist-write.log"; then
  echo "PASS  persistence writer"
else
  echo "FAIL  persistence writer rc=$WRITE_RC"
  FAILS=$((FAILS+1))
fi
if [[ "$READ_RC" -eq 0 ]] && grep -q '^PERSIST_READ ok count=5 top=persist-echo stdout=persist-ok$' "$TMP/persist-read.log"; then
  echo "PASS  persistence reader"
else
  echo "FAIL  persistence reader rc=$READ_RC"
  FAILS=$((FAILS+1))
fi

# 3. Independent prolog-rlm project-KB harness gate.
echo "== prolog-rlm custom harness =="
set +e
python3 tests/prolog-harness-gate.py 2>&1 | tee "$TMP/prolog-gate.log"
PROLOG_RC=${PIPESTATUS[0]}
set -e
if [[ "$PROLOG_RC" -eq 0 ]] && ! grep -q '^FAIL  ' "$TMP/prolog-gate.log" \
   && grep -q '^PROLOG_GATE: [0-9]* passed, 0 failed$' "$TMP/prolog-gate.log"; then
  echo "PASS  prolog harness gate"
else
  echo "FAIL  prolog harness gate rc=$PROLOG_RC"
  FAILS=$((FAILS+1))
fi

# 4. MCP stdio smoke: seed gate KB, invoke tools through MCP JSON-RPC.
echo "== MCP smoke =="
set +e
timeout 120 sbcl --script tests/seed-gate-kb.lisp "$TMP/mcp-kb" "$TMP/work/" \
  >"$TMP/seed.log" 2>&1
SEED_RC=$?
set -e
if [[ "$SEED_RC" -eq 0 ]] && grep -q '^SEEDED 8$' "$TMP/seed.log"; then
  echo "PASS  MCP gate KB seed"
else
  echo "FAIL  MCP gate KB seed rc=$SEED_RC"
  cat "$TMP/seed.log"
  FAILS=$((FAILS+1))
fi
set +e
timeout 180 python3 tests/mcp-smoke.py "$TMP/mcp-kb" "$TMP/work/" 2>&1 | tee "$TMP/mcp-smoke.log"
MCP_RC=${PIPESTATUS[0]}
set -e
if [[ "$MCP_RC" -eq 0 ]] && ! grep -q '^FAIL  ' "$TMP/mcp-smoke.log" \
   && grep -q '^MCP_SMOKE: [0-9]* passed, 0 failed$' "$TMP/mcp-smoke.log"; then
  echo "PASS  MCP stdio smoke"
else
  echo "FAIL  MCP stdio smoke rc=$MCP_RC"
  FAILS=$((FAILS+1))
fi

echo
if [[ "$FAILS" -eq 0 ]]; then
  echo "GATE PASS: symbolic-ai-multi-objective local CI gates"
  exit 0
else
  echo "GATE FAIL: $FAILS gate step(s) failed — verdict withheld"
  exit 1
fi
