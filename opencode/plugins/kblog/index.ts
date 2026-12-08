// kblog — end-of-turn KB serialization trigger.
//
// On session.idle this plugin runs `opencode-session-to-org <sessionID>` so
// every OpenCode session lands as ONE private, audited Org document under
// ai/sessions/ in the gpt-todos org-roam workspace (kb-roam-write-document
// owns identity, metadata, and atomic writes — this plugin only triggers).
//
// It also injects a short end-of-turn KB policy into every agent-loop model
// call so curated knowledge (.prolog/kb via the prolog-project-kb skill,
// shared Org memory via kb-ingest) actually gets written, while the raw
// transcript copy stays deterministic and model-independent.
//
// Guards: one sync per session at a time, plus a per-session cooldown so
// queue bursts do not hammer Emacs. KBLOG_DISABLE turns syncing off;
// KBLOG_COOLDOWN_MS overrides the cooldown (0 disables it). Failures are
// logged and never fatal — KB serialization must never break a session.
//
// Deliberately import-free of anything but node: builtins and duck-typed on
// ctx so it loads in any plugin runtime (see rmguard for the same pattern).

import { spawn } from "node:child_process"

const cooldownMs = () => Number(process.env.KBLOG_COOLDOWN_MS ?? 20000)

const KB_NUDGE = [
  "End-of-turn knowledge policy (kblog):",
  "- Durable engineering facts about the current repo go to its .prolog/kb via the prolog-project-kb skill.",
  "- Cross-project knowledge goes to the shared Org graph via kb-ingest (audited writer).",
  "- The session transcript is auto-serialized to the Org KB by the kblog plugin; never write session logs by hand.",
].join("\n")

export default {
  id: "kblog",
  async setup(ctx) {
    const inflight = new Set()
    const lastRun = new Map()

    const syncSession = (sessionID) => {
      if (process.env.KBLOG_DISABLE) return
      if (!sessionID || inflight.has(sessionID)) return
      const prev = lastRun.get(sessionID) ?? 0
      if (cooldownMs() > 0 && Date.now() - prev < cooldownMs()) return
      lastRun.set(sessionID, Date.now())
      inflight.add(sessionID)
      const child = spawn("opencode-session-to-org", [sessionID], {
        stdio: "ignore",
        env: process.env,
      })
      child.on("error", (err) => {
        inflight.delete(sessionID)
        console.error(`kblog: sync failed for ${sessionID}: ${err.message}`)
      })
      child.on("close", (code) => {
        inflight.delete(sessionID)
        if (code !== 0) {
          console.error(
            `kblog: opencode-session-to-org exited ${code} for ${sessionID}`,
          )
        }
      })
    }

    const cleanups = []

    // Session transcript serialization at end of turn.
    if (typeof ctx.event?.subscribe === "function") {
      const controller = new AbortController()
      cleanups.push(() => controller.abort())
      void (async () => {
        try {
          for await (const event of ctx.event.subscribe({
            types: ["session.idle"],
            signal: controller.signal,
          })) {
            syncSession(event?.data?.sessionID)
          }
        } catch (err) {
          if (!controller.signal.aborted) {
            console.error(`kblog: event stream ended: ${err?.message}`)
          }
        }
      })()
    } else {
      console.error("kblog: ctx.event.subscribe unavailable; idle sync disabled")
    }

    // Curated-KB nudge on every agent-loop model call.
    if (typeof ctx.session?.hook === "function") {
      await ctx.session.hook("context", (event) => {
        if (Array.isArray(event?.system)) {
          event.system.push({ type: "text", text: KB_NUDGE })
        }
      })
    } else {
      console.error("kblog: ctx.session.hook unavailable; KB nudge disabled")
    }

    return () => cleanups.forEach((fn) => fn())
  },
}
