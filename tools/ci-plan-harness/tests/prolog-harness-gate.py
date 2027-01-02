#!/usr/bin/env python3
"""Independent gate for the prolog-rlm project-KB custom harness."""
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
HARNESS = ROOT / "prolog" / "run_harness.sh"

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


def run(cmd, input_obj):
    with tempfile.TemporaryDirectory(prefix="prolog-gate-", dir="/tmp/opencode") as tmp:
        inp = Path(tmp) / "in.json"
        out = Path(tmp) / "out.json"
        inp.write_text(json.dumps(input_obj))
        proc = subprocess.run(
            ["bash", str(HARNESS), cmd, str(inp), str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            return proc.returncode, None, proc.stderr
        return 0, json.loads(out.read_text()), proc.stderr


rc, data, err = run("project-kb", {})
check("project-kb exits 0", rc == 0, err)
check("project-kb snapshot project", data and data["snapshot"]["project"] == "ci_plan_harness", data)
check("project-kb facts include typed_plan_tool",
      data and "typed_plan_tool(ci_run_plan)" in data["facts"], data)

valid_plan = {
    "plan": {
        "steps": [
            {"op": "tool", "name": "ci_run_plan", "args": {"plan": "demo"}, "bind": "p0"},
            {"op": "final", "value": {"selected_plans": ["demo"]}},
        ]
    }
}
rc, data, err = run("validate-plan", valid_plan)
check("valid typed plan accepted", rc == 0 and data and data["valid"] is True, data or err)
check("valid plan estimate steps 2",
      data and data.get("estimate", {}).get("steps") == 2, data)

invalid_plan = {
    "plan": {
        "steps": [
            {"op": "tool", "name": "rm_rf", "args": {}, "bind": "p0"},
            {"op": "final", "value": "x"},
        ]
    }
}
rc, data, err = run("validate-plan", invalid_plan)
check("unknown tool rejected", rc == 0 and data and data["valid"] is False, data or err)
check("rejection has error text", data and isinstance(data.get("error"), str) and data["error"], data)

rc, data, err = run("validate-plan", {"plan_text": "{not json"})
check("malformed plan_text rejected", rc == 0 and data and data["valid"] is False, data or err)

rc, data, err = run("build-plan", {"selected_plans": ["a", "b"], "changed_files": ["src/x"]})
check("build-plan exits 0", rc == 0, err)
check("build-plan valid", data and data["valid"] is True, data)
steps = data["plan"]["steps"] if data and data.get("plan") else []
check("build-plan has two tool steps plus final",
      len(steps) == 3 and steps[-1]["op"] == "final", steps)
check("build-plan final selected_plans",
      steps and steps[-1].get("value", {}).get("selected_plans") == ["a", "b"], steps)

print(f"PROLOG_GATE: {passed} passed, {failed} failed")
sys.exit(1 if failed else 0)
