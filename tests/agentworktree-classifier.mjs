// agentworktree classifier harness: drives the plugin's execute.before hook
// with a duck-typed ctx against a REAL throwaway git repo (primary checkout
// plus a linked worktree under $GIT_WORKTREE_ROOT) and asserts the
// agent + worktree enforcement matrix. Runs from a directory containing
// plugin.mjs (the plugin copied from
// opencode/plugins/agentworktree/index.ts, which is valid plain JS).
//
// Environment: GIT_WORKTREE_ROOT must point at the harness worktree root so
// the plugin's module-level constant matches the linked worktree created
// below (the plugin derives it from GIT_WORKTREE_ROOT / ~/git/worktrees).

import { execFileSync } from "node:child_process"
import { mkdtempSync, mkdirSync, writeFileSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import path from "node:path"

const root = mkdtempSync(path.join(tmpdir(), "agentworktree-harness-"))
const repo = path.join(root, "repo")
const slug = "repo"
const wtRoot = path.join(root, "wts")
const worktree = path.join(wtRoot, `${slug}-feat-demo`)
const plain = path.join(root, "plain")
mkdirSync(plain)

// the plugin reads GIT_WORKTREE_ROOT at module load; set it before the
// dynamic import below (static imports would hoist above this assignment)
process.env.GIT_WORKTREE_ROOT = wtRoot
const { default: plugin } = await import("./plugin.mjs")

function git(cwd, ...args) {
  execFileSync("git", ["-C", cwd, "-c", "user.email=h@local", "-c", "user.name=harness", ...args], { stdio: "ignore" })
}

mkdirSync(repo)
git(repo, "init")
writeFileSync(path.join(repo, "file.txt"), "one\n")
mkdirSync(path.join(repo, "src"))
writeFileSync(path.join(repo, "src", "mod.txt"), "x\n")
git(repo, "add", "-A")
git(repo, "commit", "-m", "init")
git(repo, "worktree", "add", "-b", "feat/demo", worktree)

const sessions = {
  top: { location: { directory: repo }, parentID: undefined },
  child: { location: { directory: repo }, parentID: "ses_parent" },
  wt: { location: { directory: worktree }, parentID: undefined },
  wtChild: { location: { directory: worktree }, parentID: "ses_parent" },
  plainSession: { location: { directory: plain }, parentID: undefined },
}

const ctx = {
  tool: {
    hook(_name, fn) {
      this._fn = fn
    },
  },
  session: {
    async get({ sessionID }) {
      return sessions[sessionID]
    },
  },
}
await plugin.setup(ctx)

async function runHook(sessionID, tool, input) {
  try {
    await ctx.tool._fn({ tool, sessionID, input, agent: "build" })
  } catch (e) {
    return String(e.message)
  }
  return null
}

const wtFilePath = path.join(worktree, "file.txt")
const primaryFile = path.join(repo, "file.txt")

const mustBlock = [
  // top-level shell mutations in the primary checkout
  ["top", "bash", { command: "rm -rf src" }],
  ["top", "bash", { command: "rm -f file.txt" }],
  ["top", "bash", { command: "sed -i 's/one/two/' file.txt" }],
  ["top", "bash", { command: "sed --in-place -e s/1/2/ file.txt" }],
  ["top", "bash", { command: "echo two > file.txt" }],
  ["top", "bash", { command: "echo more >> file.txt" }],
  ["top", "bash", { command: "echo x | tee file.txt" }],
  ["top", "bash", { command: "touch new.txt" }],
  ["top", "bash", { command: "mkdir -p a/b" }],
  ["top", "bash", { command: "mv file.txt other.txt" }],
  ["top", "bash", { command: "cp file.txt copy.txt" }],
  ["top", "bash", { command: "find . -name '*.tmp' -delete" }],
  ["top", "bash", { command: "find . -exec rm {} +" }],
  ["top", "bash", { command: "dd if=x of=file.txt" }],
  ["top", "bash", { command: "patch -p1 < fix.diff" }],
  ["top", "bash", { command: "truncate -s 0 file.txt" }],
  ["top", "bash", { command: "git apply fix.diff" }],
  ["top", "bash", { command: "git restore ." }],
  ["top", "bash", { command: "git clean -fd" }],
  ["top", "bash", { command: "git rm file.txt" }],
  ["top", "bash", { command: "shred file.txt" }],
  // direct file tools against the primary checkout
  ["top", "edit", { filePath: primaryFile, oldString: "one", newString: "two" }],
  ["top", "write", { path: primaryFile, content: "two" }],
  ["top", "edit", { filePath: "relative.txt", content: "two" }],
  // subagents inherit the primary checkout and are equally bound
  ["child", "edit", { filePath: primaryFile, oldString: "one", newString: "two" }],
  ["child", "bash", { command: "rm -rf src" }],
  // delegation from the primary checkout without a pinned worktree path
  ["top", "task", { prompt: "fix the build", agent: "general" }],
  ["top", "subagent", { prompt: "fix the build" }],
  // a session inside the linked worktree may not reach back into primary
  ["wt", "bash", { command: `cd ${repo} && sed -i 's/one/two/' file.txt` }],
  ["wt", "edit", { filePath: primaryFile, oldString: "one", newString: "two" }],
  ["wtChild", "bash", { command: `rm ${repo}/file.txt` }],
]

const mustAllow = [
  // git metadata is plumbing, not working-tree content
  ["top", "bash", { command: "echo .opencode/ >> .git/info/exclude" }],
  ["top", "write", { path: path.join(repo, ".git", "info", "exclude"), content: ".opencode/\n" }],
  // read-only and state operations in the primary checkout
  ["top", "bash", { command: "git status --short" }],
  ["top", "bash", { command: "git merge main" }],
  ["top", "bash", { command: "git pull --rebase" }],
  ["top", "bash", { command: "git commit -am 'wip'" }],
  ["top", "bash", { command: "git checkout main" }],
  ["top", "bash", { command: "git rm --cached file.txt" }],
  ["top", "bash", { command: "cat file.txt" }],
  ["top", "bash", { command: "grep -r pattern src" }],
  ["top", "bash", { command: "ls -la" }],
  ["top", "bash", { command: "nix build" }],
  ["top", "bash", { command: "python3 worktree.py add feat/demo --base main" }],
  ["top", "bash", { command: "echo note > /tmp/opencode/note" }],
  ["top", "bash", { command: "cmd 2>&1 | head" }],
  ["top", "bash", { command: "echo 'never run rm -rf src'" }],
  ["top", "bash", { command: "tea labels delete --id 7" }],
  ["top", "bash", { command: "sed s/one/two/ file.txt" }],
  // cd into the worktree makes mutations legal
  ["top", "bash", { command: `cd ${worktree} && sed -i 's/one/two/' file.txt` }],
  ["child", "bash", { command: `cd ${worktree} && rm -rf src` }],
  // file tools targeting the worktree or outside any repo
  ["top", "edit", { filePath: wtFilePath, oldString: "one", newString: "two" }],
  ["child", "write", { path: wtFilePath, content: "two" }],
  ["top", "edit", { filePath: "/tmp/opencode/scratch.txt", content: "x" }],
  // read-only agents do not need a worktree
  ["top", "task", { prompt: "map the module layout", agent: "explore" }],
  ["top", "task", { prompt: "audit the roam notes", agent: "kb-audit" }],
  // delegation with the worktree path pinned in the prompt
  ["top", "task", { prompt: `work in ${worktree}: fix the build`, agent: "general" }],
  ["top", "subagent", { prompt: `~/git/worktrees/${slug}-feat-demo: fix the build`, agent: "build" }],
  // sessions already inside the linked worktree are unrestricted
  ["wt", "bash", { command: "rm -rf build" }],
  ["wt", "bash", { command: "sed -i 's/one/two/' file.txt" }],
  ["wt", "edit", { filePath: wtFilePath, oldString: "one", newString: "two" }],
  ["wt", "task", { prompt: "fix the build without pinning anything", agent: "general" }],
  ["wtChild", "bash", { command: "rm -rf build" }],
  // non-repository directories are out of scope
  ["plainSession", "bash", { command: "rm -rf anything" }],
  ["plainSession", "write", { path: "scratch.txt", content: "x" }],
  ["plainSession", "task", { prompt: "fix the build", agent: "general" }],
]

let failed = 0
for (const [sessionID, tool, input] of mustBlock) {
  const error = await runHook(sessionID, tool, input)
  if (error === null) {
    console.error(`FAIL should block: [${sessionID}] ${tool} ${JSON.stringify(input)}`)
    failed += 1
  } else if (!error.includes("agentworktree")) {
    console.error(`FAIL wrong error for [${sessionID}] ${tool} ${JSON.stringify(input)} -> ${error}`)
    failed += 1
  }
}
for (const [sessionID, tool, input] of mustAllow) {
  const error = await runHook(sessionID, tool, input)
  if (error !== null) {
    console.error(`FAIL should allow: [${sessionID}] ${tool} ${JSON.stringify(input)} -> ${error}`)
    failed += 1
  }
}

// the refusal must teach the sanctioned workflow, not just say no
const taught = await runHook("top", "edit", { filePath: primaryFile, oldString: "a", newString: "b" })
if (!taught || !taught.includes("worktree.py") || !taught.includes("subagent")) {
  console.error(`FAIL refusal does not teach the workflow: ${taught}`)
  failed += 1
}

rmSync(root, { recursive: true, force: true })

if (failed > 0) {
  console.error(`${failed} agentworktree classifier failures`)
  process.exit(1)
}
console.log("agentworktree classifier: all cases pass")
