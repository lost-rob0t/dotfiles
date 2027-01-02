#!/usr/bin/env bash
# Regression for Forgejo #350: OpenCode secret and runtime-state surfaces stay
# ignored/untracked and are never mirrored into the generated Home Manager
# module.
#
# Usage: tests/opencode-nonmirror.sh

set -euo pipefail

repo_root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
pass=0
fail_count=0

ok() {
    pass=$((pass + 1))
    printf 'ok   %s\n' "$1"
}

fail() {
    fail_count=$((fail_count + 1))
    printf 'FAIL %s\n' "$1" >&2
}

# 1. Excluded surfaces must be matched by ignore rules.
excluded_paths=(
    ".config/opencode/service.json"
    ".config/opencode/package.json"
    ".config/opencode/bun.lock"
    ".config/opencode/node_modules/example/index.js"
    ".local/share/opencode/state.db"
    ".local/share/opencode/auth.json"
)
for path in "${excluded_paths[@]}"; do
    if git -C "$repo_root" check-ignore -q --no-index "$path"; then
        ok "ignored: $path"
    else
        fail "not ignored: $path"
    fi
done

# 2. None of the excluded surfaces may be tracked.
if git -C "$repo_root" ls-files -- \
    '.config/opencode/service.json' \
    '.config/opencode/package.json' \
    '.config/opencode/bun.lock' \
    '.config/opencode/node_modules' \
    '.local/share/opencode' | grep -q .; then
    fail "excluded OpenCode path is tracked"
else
    ok "excluded paths are untracked"
fi

# 3. Generated Nix modules must not declare secrets or runtime state.
mods_dir="$repo_root/nix/home-manager/mods"
if grep -R -n -E 'service\.json|auth\.json|\.local/share/opencode' \
    --include='opencode*.nix' "$mods_dir" >/dev/null 2>&1; then
    fail "generated module declares a non-mirrored OpenCode surface"
else
    ok "generated modules leave non-mirrored surfaces unmanaged"
fi

printf 'tests/opencode-nonmirror: %d passed, %d failed\n' "$pass" "$fail_count"
[ "$fail_count" -eq 0 ]
