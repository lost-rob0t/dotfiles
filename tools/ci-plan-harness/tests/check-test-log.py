#!/usr/bin/env python3
"""Independently verify the Lisp test log against its reported summary."""
import re
import sys

log_path = sys.argv[1]
rc = int(sys.argv[2])
min_checks = int(sys.argv[3])
expected_groups = int(sys.argv[4])

text = open(log_path).read()
pass_lines = len(re.findall(r"^PASS  ", text, re.M))
fail_lines = len(re.findall(r"^FAIL  ", text, re.M))
match = re.search(
    r"^RESULT: (\d+) checks passed, (\d+) checks failed, (\d+) test groups$",
    text,
    re.M,
)
if not match:
    print("TEST_LOG_GATE: missing RESULT summary")
    sys.exit(1)
passed, failed, groups = map(int, match.groups())
ok = (
    rc == 0
    and fail_lines == 0
    and failed == 0
    and passed == pass_lines
    and passed >= min_checks
    and groups == expected_groups
)
print(
    f"TEST_LOG_GATE: rc={rc} pass_lines={pass_lines} fail_lines={fail_lines} "
    f"summary={passed}/{failed} groups={groups} ok={ok}"
)
sys.exit(0 if ok else 1)
