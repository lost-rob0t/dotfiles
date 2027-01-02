# symbolic-ai-multi-objective — CI Plan Harness

Multi-objective symbolic CI-plan selection on **LISA** with a **Tek9 (LMDB)**
knowledge base, a **prolog-rlm project-KB custom harness** validating
**strictly neuro-symbolic Typed Plans**, and an **MCP stdio server** for agents.

Given a list of changed files, the harness:

1. reads CI plans/objectives/policies/capabilities from a Tek9 document KB
   (large KB supported through durable LMDB indexes and bounded pages);
2. runs LISA Rete rules to match changed paths against plan globs and derive
   vetoes (disabled plans, missing capabilities, policy max/min violations);
3. scores eligible plans across multiple objectives (e.g. maximize matched-file
   `hits`, minimize `cost` and `risk`, maximize `coverage`) and returns the
   weighted ranking plus Pareto frontier;
4. builds and validates a prolog-rlm typed plan through the custom project-KB
   harness;
5. exposes everything as MCP tools so agents invoke the harness directly.

Nothing executes from free-form model text: agents may only submit typed plans
containing `ci_run_plan` steps naming plan IDs; prolog-rlm validates the plan
structurally, the harness re-checks semantic eligibility for the changed files,
and commands are resolved exclusively from the trusted Tek9 KB.

## Layout

```text
symbolic-ai-multi-objective.asd
src/package.lisp      public API
src/json.lisp         JSON boundary helpers (jsown)
src/kb.lisp           Tek9 (LMDB) KB: template + multi-valued slot indexes
src/rules.lisp        LISA templates/rules + glob matcher + harvest helpers
src/engine.lisp       batched LISA evaluation, scoring, Pareto frontier
src/harness.lisp      prolog-rlm custom harness bridge + semantic plan gate
src/mcp.lisp          MCP stdio server (5 tools)
prolog/ci_harness.pl  custom prolog-rlm harness (validate/build typed plans)
prolog/run_harness.sh wrapper loading prolog-rlm via SWI library path
.prolog/kb/harness.pl durable project KB snapshot facts
bin/ci-harness        CLI / MCP server wrapper
fixtures/dotfiles-ci-plans.lisp  dotfiles workflow path-filter plan catalog
tests/                139-assertion suite, persistence roundtrip, MCP smoke
scripts/gate.sh       local CI gate (all executable checks, fail-closed)
opencode.json         MCP server registration snippet
```

## KB schema (Tek9 documents)

Fact documents use id `<template>/<escaped-id>` and value
`(:template T :id ID :slots PLIST)`. Tek9 maintains two durable indexes:

- `template` — one key per template (all fact IDs of a template, sorted);
- `slot` — multi-valued index keyed `template|slot|value` for every scalar
  slot, so goal-filtered and slot-filtered queries use direct index lookups.

Templates used by the harness:

| template | slots | purpose |
|---|---|---|
| `plan` | `:goal` optional, `:globs` list, `:commands` or `:command`, `:workdir`, `:coverage`, `:cost`, `:risk`, `:enabled`, `:requires` | CI plan definition and trusted commands |
| `objective` | `:goal` optional, `:metric`, `:direction` (`maximize`/`minimize`), `:weight` | multi-objective scoring dimension |
| `policy` | `:goal` optional, `:metric`, `:kind` (`max`/`min`), `:limit`, `:reason` | LISA veto rule input |
| `capability` | `:available` 0/1 | LISA missing-capability veto input |

The `hits` metric is derived by the engine from LISA `ci-match` facts: number
of distinct changed files matched by the plan.

## LISA rules

`src/rules.lisp` defines templates `ci-plan`, `ci-plan-glob`, `ci-changed-file`,
`ci-match`, `ci-metric`, `ci-policy`, `ci-capability`, `ci-requirement`,
`ci-veto` and five forward rules:

- `ci-match-plan-glob` — glob test (`*`, `?`, `**`) asserts `ci-match`;
- `ci-reject-disabled` — plan enabled 0;
- `ci-reject-missing-capability` — required capability absent/0;
- `ci-reject-policy-max` — metric > policy limit;
- `ci-reject-policy-min` — metric < policy limit.

Working memory is reset per batch, policies/capabilities/changed files/plans are
asserted, `(run)` reaches quiescence, and matches/vetoes are harvested. Plans
with zero matches are filtered by the engine (`engine-match-filter`).

## Multi-objective scoring

For eligible plans, each objective metric is normalized to `[0,1]` (maximize
`(v-min)/(max-min)`, minimize `(max-v)/(max-min)`), weighted, and averaged by
total weight for `weighted-score`. Pareto dominance uses normalized utility
vectors (A dominates B iff every objective is >= and one is strictly >).
`ranked` is sorted by weighted score then plan id; `frontier` contains the
non-dominated plans. Equal-score ties are deterministic.

## prolog-rlm custom harness and typed plans

`prolog/ci_harness.pl` runs with `swipl -p library=<prolog-rlm-root>/prolog`
(see `prolog/run_harness.sh`, `PROLOG_RLM_ROOT` defaults to
`/home/unseen/starintel/prolog-rlm`) and exposes:

- `project-kb` — exports `project_kb_snapshot/2` facts from
  `.prolog/kb/harness.pl` as `{snapshot, facts}`;
- `validate-plan` — parses/validates a typed plan JSON object or text with
  `rlm_plan:plan_parse/2` and `rlm_plan:plan_validate/4` against the project KB
  capability `typed_plan_tool(ci_run_plan)`;
- `build-plan` — builds a typed plan from selected plan IDs
  (`tool(ci_run_plan, ...)` steps plus final `selected_plans`) and validates it.

Strictly neuro-symbolic admission in `execute-typed-plan`:

1. structural parse/validation through prolog-rlm (`valid`);
2. semantic gate: every step/final plan ID must be in the eligible ranked set
   for the supplied `changed_files`;
3. final `selected_plans` must exactly match the tool step plan IDs;
4. commands are looked up from the Tek9 KB for the named plan IDs only;
5. `execute` defaults to false; execution runs trusted KB commands with
   `timeout` in the plan workdir and returns status/stdout/stderr.

Invalid tools, malformed plans, or ineligible plan IDs are rejected without
execution.

## MCP server

`opencode.json` registers `bin/ci-harness serve`. Supported tools:

- `ci_select_plans {changed_files, goal?, batch_size?, capabilities?}` — runs
  Tek9+LISA+multi-objective selection and returns ranking/frontier/vetoes/
  matches plus the validated typed plan;
- `ci_validate_plan {plan, changed_files?}` — structural prolog-rlm validation
  plus optional semantic admission;
- `ci_run_plan {plan, changed_files, execute?, timeout?}` — strict validation,
  semantic gate, optional trusted command execution;
- `ci_project_kb {}` — project KB snapshot/facts;
- `ci_kb_stats {}` — Tek9 document counts.

CLI helpers: `bin/ci-harness project-kb`, `bin/ci-harness seed-dotfiles --kb
PATH`, `bin/ci-harness select --kb PATH --goal G --changed PATH...`.

## Dotfiles CI catalog

`fixtures/dotfiles-ci-plans.lisp` models the dotfiles workflow path filters
(android-emacs, nix, llm-log-qtile, kb-roam, prolog-rlm-tool, termux-client,
termux-couchdb, zara-workflows, docs-literate) with local commands and
multi-objective metadata (hits/cost/risk/coverage). Seed and query:

```sh
bin/ci-harness seed-dotfiles --kb /tmp/opencode/ci-dotfiles-kb/
bin/ci-harness select --kb /tmp/opencode/ci-dotfiles-kb/ --goal dotfiles \
  --changed nix/home-manager/mods/llm.nix \
  --changed tests/starintel-llm-harness.py --changed flake.nix
```

## Local CI gate

```sh
bash scripts/gate.sh
```

Observed result (2027-01-01, SBCL 2.6.9, SWI-Prolog 10.0.2, LMDB 0.9.36):

- Lisp suite: **139 checks passed, 0 failed, 11 test groups** (independent log
  checker confirms summary matches pass lines);
- cross-process Tek9 persistence: writer `facts=5`, reader `count=5
  top=persist-echo stdout=persist-ok`;
- independent prolog-rlm harness gate: **12 passed, 0 failed**;
- MCP stdio smoke (seed + tools/list + select/validate/run execute):
  **23 passed, 0 failed**;
- large-KB test: **100,053 facts inserted in ~2.18s**, indexed goal selection
  evaluated **50 target plans in 3 batches** (no scan of 50k archive plans or
  50k noise facts).

Final line: `GATE PASS: symbolic-ai-multi-objective local CI gates`.

Symbolic-design evidence record:
`ev-1798851316.232128-cputime` (exit code 0, stdout sha256
`eafafd09618651f9ffb7292d38962a6d9baaa218feaa268fa6ddde5732bdc4e7`).
Design audit verdicts: `symbolic_audit` kind `lisa-lisp` **pass**, kind
`symbolic-ai` **pass** (0 findings); design loop decision record
`.project-docs/decisions/ADR-ci-plan-harness.json` status `realized`.
