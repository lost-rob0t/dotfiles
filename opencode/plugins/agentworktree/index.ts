// agentworktree — strictly enforces the agent + git-worktree workflow:
// no session mutates a repository's primary checkout directly; file work
// is delegated to subagents running inside git worktrees created by the
// git-worktrees skill under ~/git/worktrees (or $GIT_WORKTREE_ROOT).
//
// Layering (keep in sync with the siblings):
//   opencode-security.nix rmguard    — destructive-command backstop
//   this plugin                      — primary-checkout is agent-read-only
//   git-worktrees skill              — the sanctioned worktree workflow
//
// Classification rules:
//   * A mutation is denied when its resolved target lands inside the
//     session repo's PRIMARY worktree (`git worktree list` entry zero),
//     regardless of whether the session is the top-level session or a
//     subagent. Linked worktrees are always free.
//   * edit/write/patch tools are denied by their target path.
//   * shell commands are denied by command word: only actual file-mutating
//     utilities count (rm, mv, cp, tee, sed -i, find -delete, dd of=, git
//     apply/restore/rm/clean -f, redirects, ...). Read-only or non-file
//     verbs never trip the guard; `cd` inside a command is tracked so
//     `cd <worktree> && <mutate>` stays legal, and git plumbing (merge,
//     pull, commit, branch) stays legal because landing merged work is
//     how worktree branches ship.
//   * task/subagent delegation from a top-level session inside the
//     primary checkout must pin a worktree path under the worktree root
//     in its prompt. Read-only agents (explore, kb-audit, kb-ingest) are
//     exempt: research does not need a worktree.
//
// Known limits (documented, not hidden): shell commands that mutate
// through interpreters (`python3 -c 'open(...)'`, compilers writing build
// artifacts, `pip install -e .`) are not statically classifiable and are
// caught by workflow discipline plus the delegation gate, not here.

import { execFile } from "node:child_process"
import { promisify } from "node:util"
import { homedir } from "node:os"
import path from "node:path"

const execFileAsync = promisify(execFile)

const HOME = homedir()
const WORKTREE_ROOT = path.normalize(
  (process.env.GIT_WORKTREE_ROOT && process.env.GIT_WORKTREE_ROOT.startsWith("~")
    ? process.env.GIT_WORKTREE_ROOT.replace(/^~(?=\/|$)/, HOME)
    : process.env.GIT_WORKTREE_ROOT) || path.join(HOME, "git", "worktrees"),
)

const SCRIPT = path.join(HOME, ".config/opencode/skills/git-worktrees/scripts/worktree.py")

// Tools this guard inspects; everything else returns immediately.
const WATCHED = /^(edit|write|patch|multiedit|apply_patch|applypatch|bash|shell|terminal|task|subagent|agent)$/i
const FILE_MUTATOR = /(edit|write|patch|apply)/i
const READ_ONLY_TOOL = /read/i
const SHELL = /^(bash|shell|terminal)$/
const SPAWN = /^(task|subagent|agent)$/

// Agents whose delegation never needs a worktree (read-only or writers of
// non-repository state such as the Org notes graph).
const READ_ONLY_AGENTS = new Set(["explore", "kb-audit", "kb-ingest"])

// Worktree identity is stable within a session; cache git facts briefly so
// hot tool streams do not re-exec git for every call.
const FACTS_TTL_MS = 60_000
const factsCache = new Map()

const SEGMENT_SPLIT = /(\|\||&&|[;|&\n()]|\$\()/
const TOKEN_SPLIT = /\s+/

// prefixes that wrap a real command; walk past them to find the command word
const WRAPPERS = new Set([
  "sudo", "nohup", "nice", "time", "env", "command", "exec",
  "stdbuf", "timeout", "watch", "xargs",
])

function stripPath(token) {
  return token.slice(token.lastIndexOf("/") + 1)
}

function expandTarget(target) {
  let t = target.replace(/^\$HOME(?=\/|$)/, HOME)
  if (t === "~") return HOME
  if (t.startsWith("~/")) t = t.replace(/^~(?=\/)/, HOME)
  return t
}

function resolveAgainst(cwd, target) {
  const expanded = expandTarget(target)
  return path.resolve(path.isAbsolute(expanded) ? expanded : path.join(cwd, expanded))
}

// under(child, parent): true when child is parent or inside it
function under(child, parent) {
  const rel = path.relative(path.normalize(parent), path.normalize(child))
  return rel === "" || (!rel.startsWith(`..${path.sep}`) && rel !== ".." && !path.isAbsolute(rel))
}

// git metadata under <repo>/.git (refs, hooks, info/exclude) is git's own
// domain, not working-tree content; plumbing writes there are legitimate
function underWorkingTree(child, main) {
  if (!under(child, main)) return false
  return !path.relative(main, child).split(path.sep).includes(".git")
}

function projectSlug(toplevel) {
  let name = path.basename(toplevel)
  if (name.endsWith(".git")) name = name.slice(0, -".git".length)
  return name.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "")
}

async function gitFacts(dir) {
  const cached = factsCache.get(dir)
  if (cached && Date.now() - cached.at < FACTS_TTL_MS) return cached.facts
  let facts
  try {
    const { stdout: top } = await execFileAsync("git", ["-C", dir, "rev-parse", "--show-toplevel"])
    const { stdout: list } = await execFileAsync("git", ["-C", dir, "worktree", "list", "--porcelain"])
    const worktrees = []
    for (const line of list.split("\n")) {
      if (line.startsWith("worktree ")) worktrees.push(path.normalize(line.slice("worktree ".length).trim()))
    }
    facts = {
      repo: true,
      toplevel: path.normalize(top.trim()),
      main: worktrees[0] || path.normalize(top.trim()),
      worktrees,
    }
  } catch {
    facts = { repo: false }
  }
  factsCache.set(dir, { at: Date.now(), facts })
  return facts
}

// strip quoted spans so describing a mutation never trips the classifier
function unquoted(command) {
  return command
    .replace(/"(?:[^"\\]|\\.)*"/g, ' "" ')
    .replace(/'(?:[^'\\]|\\.)*'/g, " '' ")
}

// resolve the command word of one segment, skipping VAR=value assignments
// and wrapper prefixes (sudo, xargs, env, ...)
function commandWord(tokens) {
  let i = 0
  while (i < tokens.length) {
    const token = tokens[i]
    if (/^[A-Za-z_][A-Za-z0-9_]*=/.test(token)) {
      i += 1
      continue
    }
    const head = stripPath(token)
    if (WRAPPERS.has(head) || head === "\\") {
      i += 1
      continue
    }
    return { head, rest: tokens.slice(i + 1) }
  }
  return { head: "", rest: [] }
}

const positionalArgs = (args) => args.filter((a) => !a.startsWith("-"))

// candidate mutation targets of one segment, or null when the command word
// is not a file mutator; "." means "acts on the effective cwd itself".
// Returns { targets, base } where base overrides the tracked cwd (git -C).
function mutationTargets(head, tokens) {
  const { rest } = commandWord(tokens)
  const positional = positionalArgs(rest)
  switch (head) {
    case "rm":
    case "rmdir":
    case "touch":
    case "mkdir":
    case "chmod":
    case "chown":
    case "chgrp":
    case "shred":
    case "truncate":
    case "tee":
    case "mktemp":
      return { targets: positional, base: null }
    case "mv":
    case "cp":
    case "install":
    case "rsync":
    case "ln":
    case "sponge":
      return positional.length > 0 ? { targets: [positional[positional.length - 1]], base: null } : { targets: [], base: null }
    case "sed":
      return rest.some((a) => a === "-i" || a.startsWith("-i") || a === "--in-place")
        ? { targets: positional.slice(1), base: null }
        : null
    case "patch":
      return { targets: ["."], base: null }
    case "find": {
      if (!rest.some((a) => a === "-delete" || (a === "-exec" && stripPath(rest[rest.indexOf(a) + 1] ?? "") === "rm"))) return null
      const roots = []
      for (const a of rest) {
        if (a.startsWith("-")) break
        roots.push(a)
      }
      return { targets: roots.length > 0 ? roots : ["."], base: null }
    }
    case "dd": {
      const of = rest.find((a) => a.startsWith("of="))
      return of ? { targets: [of.slice(3)], base: null } : null
    }
    case "git": {
      const sub = (rest[0] ?? "").toLowerCase()
      let base = null
      for (let i = 0; i < rest.length - 1; i += 1) {
        if (rest[i] === "-C") base = rest[i + 1]
      }
      if (sub === "apply" || sub === "restore" || (sub === "checkout" && rest.includes("--"))) {
        return { targets: ["."], base }
      }
      if (sub === "clean" && rest.some((a) => a.startsWith("-") && /[fF]/.test(a.slice(1)))) {
        return { targets: ["."], base }
      }
      if (sub === "rm" && !rest.includes("--cached")) {
        return { targets: positionalArgs(rest.slice(1)), base }
      }
      return null
    }
    default:
      return null
  }
}

// walk the command in execution order, tracking cd/pushd, and collect every
// mutation target that resolves inside the primary checkout
function shellViolations(command, baseDir, primary) {
  const hits = []
  let cwd = baseDir
  for (const raw of unquoted(command).split(SEGMENT_SPLIT)) {
    const segment = raw.trim()
    if (!segment) continue
    if (segment === "(" || segment === ")" || segment === "$(") {
      cwd = baseDir
      continue
    }
    if (/^(?:\|\||&&|[;|&])$/.test(segment)) continue
    const cd = segment.match(/^(?:cd|pushd)\s+(\S+)/)
    if (cd) {
      const target = expandTarget(cd[1])
      if (target !== "-") cwd = resolveAgainst(cwd, target)
      continue
    }
    const tokens = segment.split(TOKEN_SPLIT).filter(Boolean)
    const head = commandWord(tokens).head
    const verdict = mutationTargets(head, tokens)
    if (verdict !== null) {
      const origin = verdict.base ? resolveAgainst(cwd, verdict.base) : cwd
      for (const target of verdict.targets) {
        const abs = resolveAgainst(origin, target)
        if (underWorkingTree(abs, primary)) hits.push(abs)
      }
    }
    for (const m of segment.matchAll(/(?:^|[\s;&|])(?:\d*>>?|&>?)\s*([^\s;&|]+)/g)) {
      const target = m[1]
      if (target.startsWith("&")) continue // 2>&1 style fd dups
      const abs = resolveAgainst(cwd, target)
      if (underWorkingTree(abs, primary)) hits.push(abs)
    }
  }
  return hits
}

function workflowRefusal(kind, repoName) {
  return (
    `agentworktree DENY (${kind}): the primary checkout of ${repoName} is agent-read-only. ` +
    `File work must be delegated to a subagent inside a git worktree. Steps: ` +
    `1) create one with \`python3 ${SCRIPT} add <branch> --base <default-branch>\` (or the /worktree command); ` +
    `2) spawn the subagent with a prompt that pins the printed worktree path under ${WORKTREE_ROOT}; ` +
    `3) verify and ship the branch from the worktree. Read-only research belongs in the explore agent.`
  )
}

function subagentRefusal(repoName) {
  return (
    `agentworktree DENY: subagents must not mutate the primary checkout of ${repoName}. ` +
    `Write only inside the worktree path pinned in your task prompt (under ${WORKTREE_ROOT}); ` +
    `if no worktree was pinned, report back and ask the parent to create one via ` +
    `\`python3 ${SCRIPT} add <branch> --base <default-branch>\`.`
  )
}

function delegationRefusal(repoName, expectedPrefix) {
  return (
    `agentworktree DENY: delegations from the primary checkout of ${repoName} must run in a git worktree. ` +
    `Create one first with \`python3 ${SCRIPT} add <branch> --base <default-branch>\` (or /worktree), ` +
    `then include its printed path (expected prefix ${expectedPrefix}) in the subagent prompt. ` +
    `Read-only research should use the explore agent instead.`
  )
}

export default {
  id: "agentworktree",
  async setup(ctx) {
    await ctx.tool.hook("execute.before", async (event) => {
      const name = String(event?.tool ?? "").toLowerCase()
      if (!WATCHED.test(name)) return

      let session
      try {
        session = await ctx.session.get({ sessionID: event.sessionID })
      } catch {
        return // cannot classify; fail open rather than brick the session
      }
      const dir = session?.location?.directory
      if (!dir) return
      const facts = await gitFacts(dir)
      if (!facts.repo) return
      const repoName = path.basename(facts.main)
      const input = (event.input ?? {}) instanceof Object ? event.input : {}

      // 1. delegation gate: top-level sessions in the primary checkout must
      //    pin a worktree path when spawning mutating agents
      if (SPAWN.test(name)) {
        if (session.parentID) return
        if (facts.toplevel !== facts.main) return
        const agent = String(input.agent ?? input.subagent ?? "general").toLowerCase()
        if (READ_ONLY_AGENTS.has(agent)) return
        const prompt = String(input.prompt ?? "")
        if (!prompt) return
        const slug = projectSlug(facts.main)
        const pinned =
          prompt.toLowerCase().includes(path.join(WORKTREE_ROOT, `${slug}-`).toLowerCase()) ||
          prompt.toLowerCase().includes(`~/git/worktrees/${slug}-`)
        if (!pinned) throw new Error(delegationRefusal(repoName, path.join(WORKTREE_ROOT, `${slug}-*`)))
        return
      }

      // 2. file-mutating tools: deny by resolved target path
      if (FILE_MUTATOR.test(name) && !READ_ONLY_TOOL.test(name)) {
        const raw = input.filePath ?? input.path ?? input.file
        if (typeof raw !== "string" || !raw) return
        const abs = resolveAgainst(dir, raw)
        if (underWorkingTree(abs, facts.main)) {
          if (session.parentID) throw new Error(subagentRefusal(repoName))
          throw new Error(workflowRefusal("direct file mutation", repoName))
        }
        return
      }

      // 3. shell commands: deny by command word and redirect targets
      if (SHELL.test(name)) {
        const raw = String(input.command ?? input.cmd ?? "")
        if (!raw) return
        const hits = shellViolations(raw, dir, facts.main)
        if (hits.length > 0) {
          const detail = hits.slice(0, 3).join(", ")
          if (session.parentID) throw new Error(`${subagentRefusal(repoName)} (targets: ${detail})`)
          throw new Error(`${workflowRefusal("shell mutation", repoName)} (targets: ${detail})`)
        }
      }
    })
  },
}
