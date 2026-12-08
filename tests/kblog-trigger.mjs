// kblog trigger harness: drives the plugin's session.idle subscription with a
// duck-typed ctx and asserts trigger/guard behavior. Runs from a directory
// containing plugin.mjs (the plugin copied from
// opencode/plugins/kblog/index.ts, which is valid plain JS apart from the
// import) and a fake opencode-session-to-org on PATH that logs its argument.

import plugin from "./plugin.mjs";
import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, existsSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

function makeCtx() {
  // Async-iterable event queue the harness feeds idle events into.
  const queue = [];
  let wake = null;
  const subscribe = async function* ({ signal } = {}) {
    while (!signal?.aborted) {
      if (queue.length === 0) {
        await new Promise((resolve) => {
          wake = resolve;
        });
        continue;
      }
      yield queue.shift();
    }
  };
  const hooks = {};
  return {
    event: { subscribe },
    session: {
      hook(name, fn) {
        hooks[name] = fn;
      },
    },
    _push(event) {
      queue.push(event);
      wake?.();
      wake = null;
    },
    _hooks: hooks,
  };
}

async function settle(ms = 400) {
  await new Promise((resolve) => setTimeout(resolve, ms));
}

// Deterministic wait: poll until the fake CLI logged `count` invocations so
// slow sandbox machines do not turn timing into flaky failures.
async function waitFor(file, count, timeoutMs = 5000) {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    if (invocations(file).length >= count) return true;
    await new Promise((resolve) => setTimeout(resolve, 25));
  }
  return invocations(file).length >= count;
}

const bin = mkdtempSync(join(tmpdir(), "kblog-bin-"));
const fakeCli = join(bin, "opencode-session-to-org");
// One log line per invocation: the session id it was called with.
spawnSync("sh", ["-c", `cat > '${fakeCli}' <<'EOF'
#!/bin/sh
echo "$1" >> "$KBLOG_TEST_LOG"
EOF`]);
spawnSync("chmod", ["755", fakeCli]);

process.env.PATH = `${bin}:${process.env.PATH}`;

let failures = 0;
const expect = (cond, label) => {
  if (!cond) {
    failures += 1;
    console.error(`FAIL: ${label}`);
  } else {
    console.log(`ok: ${label}`);
  }
};

const invocations = (file) =>
  existsSync(file)
    ? readFileSync(file, "utf8").trim().split("\n").filter(Boolean)
    : [];

// --- scenario 1: every idle turn triggers a sync with cooldown off --------
process.env.KBLOG_COOLDOWN_MS = "0";
const log1 = join(bin, "invocations1.log");
process.env.KBLOG_TEST_LOG = log1;
const ctx1 = makeCtx();
await plugin.setup(ctx1);
ctx1._push({ type: "session.idle", data: { sessionID: "ses_aaa" } });
ctx1._push({ type: "session.idle", data: { sessionID: "ses_bbb" } });
// The duplicate ses_aaa push lands while ses_aaa is still in-flight, so the
// in-flight guard coalesces it: exactly one invocation per distinct session.
await waitFor(log1, 2);
expect(invocations(log1).join(",") === "ses_aaa,ses_bbb",
  `in-flight guard gives one sync per session per burst (got: ${invocations(log1).join(",")})`);
// After the burst settles, a new turn for the same session syncs again.
ctx1._push({ type: "session.idle", data: { sessionID: "ses_aaa" } });
await waitFor(log1, 3);
expect(invocations(log1).join(",") === "ses_aaa,ses_bbb,ses_aaa",
  `a later idle for the same session triggers a new sync (got: ${invocations(log1).join(",")})`);
expect(typeof ctx1._hooks.context === "function", "context nudge hook registered");
const sysParts = [];
ctx1._hooks.context({ system: sysParts });
expect(sysParts[0]?.text?.includes("prolog-project-kb"), "nudge mentions project-kb");

// --- scenario 2: cooldown guard collapses rapid duplicate triggers --------
process.env.KBLOG_COOLDOWN_MS = "60000";
const log2 = join(bin, "invocations2.log");
process.env.KBLOG_TEST_LOG = log2;
const ctx2 = makeCtx();
await plugin.setup(ctx2);
ctx2._push({ type: "session.idle", data: { sessionID: "ses_ccc" } });
ctx2._push({ type: "session.idle", data: { sessionID: "ses_ccc" } });
await waitFor(log2, 1);
expect(invocations(log2).join(",") === "ses_ccc",
  `cooldown collapses rapid idles for one session (got: ${invocations(log2).join(",")})`);
// Give any illicit second invocation time to show up before judging.
await settle(200);

// --- scenario 3: KBLOG_DISABLE silences the trigger -----------------------
process.env.KBLOG_DISABLE = "1";
const log3 = join(bin, "invocations3.log");
process.env.KBLOG_TEST_LOG = log3;
const ctx3 = makeCtx();
await plugin.setup(ctx3);
ctx3._push({ type: "session.idle", data: { sessionID: "ses_ddd" } });
await settle();
expect(!existsSync(log3), "KBLOG_DISABLE stops all syncs");
delete process.env.KBLOG_DISABLE;

// --- scenario 4: malformed events do not throw ----------------------------
process.env.KBLOG_COOLDOWN_MS = "0";
const log4 = join(bin, "invocations4.log");
process.env.KBLOG_TEST_LOG = log4;
const ctx4 = makeCtx();
await plugin.setup(ctx4);
ctx4._push({ type: "session.idle" });
ctx4._push({ type: "session.idle", data: {} });
await settle();
expect(invocations(log4).length === 0, "malformed idle events are ignored");

if (failures > 0) {
  console.error(`kblog harness: ${failures} failure(s)`);
  process.exit(1);
}
console.log("kblog harness: all assertions passed");
