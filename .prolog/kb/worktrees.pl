% worktrees.pl -- the ~/git/worktrees layout and the worktree-gc script.
% Verified 2026-12-15 on branch feat/worktree-gc (real 780-dir dry run).

worktree_root('/home/unseen/git/worktrees').
worktree_entry_naming('<repo>-<flattened-branch>', 'e.g. dotfiles-feat-worktree-gc holds branch feat/worktree-gc of the dotfiles repo').

worktree_kind(linked,
    'dir/.git is a file pointing at <main>/.git/worktrees/<name>; branch refs and objects live in the main checkout, so deleting the worktree never loses commits').
worktree_kind(standalone_clone,
    'dir/.git is a directory; a full clone whose branch exists only in the clone unless a sibling checkout shares the origin URL and branch tip').
worktree_kind(broken,
    'git rev-parse fails or the main checkout is gone; these are worktrees of moved/deleted main repos (e.g. the old starintel-server checkouts) - report only, never auto-remove').

% Where sibling main checkouts live, used to map a standalone clone to the
% checkout that owns its branch.
main_checkout_scan_roots(['~/git', '~/Documents/Projects', '~/Documents/AI',
                          '~/starintel', '~/share', '~/.dotfiles']).

owner('scripts/worktree-gc', 'reports and garbage-collects stale merged worktrees; installed as a command via nix/home-manager/mods/worktree-gc.nix').
worktree_gc_signals(['stale (older than --months, default 3; touch = max of branch tip commit date, worktree mtime, and access time)',
                     'merged (branch tip ancestor of origin/<default> OR merged forge PR)',
                     'branch-on-main (linked worktrees share main refs; standalone clones need a sibling checkout with the same origin and tip)']).
worktree_gc_guards(['dirty tracked or untracked worktrees are never removed',
                    'detached-HEAD worktrees are never removed',
                    'broken worktrees are reported only',
                    'a worktree containing cwd is skipped during --gc',
                    'branch deletion uses git branch -d (safe delete) only',
                    'a stale worktree that was only READ recently reports as recent-access, not recent']).

% The atime signal requires scan discipline: /home is relatime, so any
% unguarded content access (ls, stat of $d/.git, git commands) updates a
% stale worktree's atime and every subsequent run would see the last scan
% instead of the last real use. The caller stats the atime first, passes it
% to inspect_dir, and touch -a -d restores it after inspection. Restoring
% bumps ctime only, which no signal reads.
invariant(worktree_gc_atime_discipline,
    'capture atime via stat -c %X BEFORE touching the worktree contents; restore with touch -a -d after inspection; capture-restore is what makes repeated runs and the regression tests stable').

forge_merged_query(forgejo,
    'tea pr list --repo SLUG --state closed -f index,state,head -o json; entries with state == "merged"; -l is login, --lm is limit').
forge_merged_query(github,
    'gh pr list -R SLUG --state merged --json headRefName --jq ".[].headRefName"').
forge_merged_cache('$XDG_CACHE_HOME/worktree-gc/<host>-<slug>.json with a 7 day TTL').

nix_package('nix/home-manager/mods/worktree-gc.nix', 'command on PATH after home-manager switch; shellcheck-clean enforced by writeShellApplication').
regression_test('tests/worktree-gc.sh', 'real git fixture: merged/stale/fresh/dirty/unmerged/standalone/broken; asserts verdicts, JSON, and gc actions').
tasks_org_blocks(['worktree-gc-report', 'worktree-gc-report-local', 'worktree-gc-json', 'worktree-gc-remove']).
