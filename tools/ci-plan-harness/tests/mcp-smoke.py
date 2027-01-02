#!/usr/bin/env python3
"""End-to-end MCP stdio smoke test for the CI plan harness."""
import json
import os
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WRAPPER = ROOT / "bin" / "ci-harness"
KB = sys.argv[1]
WORKDIR = sys.argv[2]

passed = 0
failed = 0


def check(label, condition, detail=""):
    global passed, failed
    if condition:
        passed += 1
        print(f"PASS  {label}")
    else:
        failed += 1
        print(f"FAIL  {label} :: {detail}")


class MCP:
    def __init__(self):
        env = dict(os.environ)
        env["CI_HARNESS_KB"] = KB
        self.proc = subprocess.Popen(
            ["bash", str(WRAPPER), "serve", "--kb", KB],
            cwd=str(ROOT),
            env=env,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
        )
        self.next_id = 0

    def send(self, obj):
        self.proc.stdin.write(json.dumps(obj) + "\n")
        self.proc.stdin.flush()

    def request(self, method, params=None):
        self.next_id += 1
        rid = self.next_id
        msg = {"jsonrpc": "2.0", "id": rid, "method": method}
        if params is not None:
            msg["params"] = params
        self.send(msg)
        line = self.proc.stdout.readline()
        if not line:
            err = self.proc.stderr.read()
            raise RuntimeError(f"server closed unexpectedly: {err}")
        reply = json.loads(line)
        if reply.get("id") != rid:
            raise RuntimeError(f"id mismatch: {reply}")
        return reply

    def call_tool(self, name, args):
        reply = self.request("tools/call", {"name": name, "arguments": args})
        result = reply.get("result", {})
        structured = result.get("structuredContent", {})
        return result, structured

    def close(self):
        try:
            self.proc.stdin.close()
        except Exception:
            pass
        try:
            self.proc.wait(timeout=20)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            self.proc.wait()
        return self.proc.stderr.read()


mcp = MCP()
try:
    reply = mcp.request(
        "initialize",
        {
            "protocolVersion": "2025-11-25",
            "capabilities": {},
            "clientInfo": {"name": "gate", "version": "1"},
        },
    )
    result = reply.get("result", {})
    check("mcp initialize returns serverInfo",
          result.get("serverInfo", {}).get("name") == "ci-plan-harness", reply)
    mcp.send({"jsonrpc": "2.0", "method": "notifications/initialized"})

    tools = mcp.request("tools/list", {})["result"]["tools"]
    names = {t["name"] for t in tools}
    check("mcp lists 5 tools", len(tools) == 5, tools)
    check("mcp tool names complete",
          names == {"ci_select_plans", "ci_validate_plan", "ci_run_plan",
                    "ci_project_kb", "ci_kb_stats"}, names)

    result, data = mcp.call_tool("ci_project_kb", {})
    check("mcp project_kb tool ok", not result.get("isError"), result)
    check("mcp project_kb facts present",
          data.get("snapshot", {}).get("project") == "ci_plan_harness", data)

    result, stats = mcp.call_tool("ci_kb_stats", {})
    check("mcp kb_stats plan count 3", stats.get("plan") == 3, stats)

    result, sel = mcp.call_tool("ci_select_plans",
                                {"changed_files": ["src/app.lisp"], "goal": "gate"})
    check("mcp select tools/call ok", not result.get("isError"), result)
    check("mcp select typed plan valid", sel.get("typed_plan_valid") is True, sel)
    selection = sel.get("selection", {})
    check("mcp select evaluated 3 plans", selection.get("evaluated") == 3, selection)
    check("mcp select eligible 1 plan", selection.get("eligible") == 1, selection)
    check("mcp select frontier gate-echo",
          selection.get("frontier") == ["gate-echo"], selection)
    check("mcp select vetoed disabled plan",
          any(v.get("id") == "gate-disabled" and v.get("rule") == "ci-reject-disabled"
              for v in selection.get("vetoes", [])), selection)
    typed_plan = sel.get("typed_plan")
    check("mcp select typed plan has 2 steps",
          isinstance(typed_plan, dict) and len(typed_plan.get("steps", [])) == 2,
          typed_plan)

    result, validate = mcp.call_tool("ci_validate_plan", {"plan": typed_plan})
    check("mcp validate typed plan accepted",
          validate.get("valid") is True and validate.get("accepted") is True, validate)

    result, dry = mcp.call_tool("ci_run_plan",
                                {"plan": typed_plan,
                                 "changed_files": ["src/app.lisp"],
                                 "execute": False})
    check("mcp run dry-run accepted", dry.get("accepted") is True, dry)
    check("mcp run dry-run not executed", dry.get("executed") is False, dry)
    check("mcp run dry-run command present",
          dry.get("results", [{}])[0].get("commands") == ["printf gate-ok"], dry)

    result, run = mcp.call_tool("ci_run_plan",
                                {"plan": typed_plan,
                                 "changed_files": ["src/app.lisp"],
                                 "execute": True})
    check("mcp run execute accepted", run.get("accepted") is True, run)
    check("mcp run execute executed", run.get("executed") is True, run)
    run0 = run.get("results", [{}])[0].get("runs", [{}])[0]
    check("mcp run execute status 0", run0.get("status") == 0, run0)
    check("mcp run execute stdout", run0.get("stdout") == "gate-ok", run0)

    docs_plan = {
        "steps": [
            {"op": "tool", "name": "ci_run_plan",
             "args": {"plan": "docs-check"}, "bind": "p0"},
            {"op": "final", "value": {"selected_plans": ["docs-check"]}},
        ]
    }
    result, tampered = mcp.call_tool(
        "ci_validate_plan",
        {"plan": docs_plan, "changed_files": ["src/app.lisp"]},
    )
    check("mcp semantic gate rejects ineligible plan",
          tampered.get("valid") is True and tampered.get("accepted") is False,
          tampered)

    bad_plan = {
        "steps": [
            {"op": "tool", "name": "rm_rf", "args": {}, "bind": "p0"},
            {"op": "final", "value": "x"},
        ]
    }
    result, bad = mcp.call_tool("ci_validate_plan", {"plan": bad_plan})
    check("mcp rejects unknown tool typed plan", bad.get("valid") is False, bad)
finally:
    stderr = mcp.close()

print(f"MCP_SMOKE: {passed} passed, {failed} failed")
if failed:
    print("server stderr tail:", stderr[-2000:], file=sys.stderr)
sys.exit(1 if failed else 0)
