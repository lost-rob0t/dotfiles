#!/usr/bin/env bash
# Run the prolog-rlm project-KB custom harness.
set -euo pipefail
DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RLM_ROOT="${PROLOG_RLM_ROOT:-/home/unseen/starintel/prolog-rlm}"
if [[ ! -f "$RLM_ROOT/prolog/rlm_plan.pl" ]]; then
  echo "prolog-rlm checkout not found at $RLM_ROOT (set PROLOG_RLM_ROOT)" >&2
  exit 2
fi
exec swipl -p "library=$RLM_ROOT/prolog" -q -s "$DIR/ci_harness.pl" -- "$@"
