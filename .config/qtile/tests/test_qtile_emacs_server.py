#!/usr/bin/env python3
"""Regression tests for the dotfiles-owned Qtile Emacs server startup."""

import os
from pathlib import Path
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[3]
AUTOSTART = ROOT / ".config" / "qtile" / "scripts" / "autostart.sh"
SCRIPTS = ROOT / ".config" / "qtile" / "scripts"


class QtileEmacsServerTests(unittest.TestCase):
    def test_autostart_ensures_the_default_server_without_editor_fallback(self):
        text = AUTOSTART.read_text(encoding="utf-8")
        self.assertIn("timeout 5 emacsclient -a false --eval t", text)
        self.assertIn('setsid "$emacs_bin" --daemon', text)
        self.assertIn(".local/bin/emacs", text)
        self.assertNotIn("--daemon=qtile", text)
        self.assertNotIn("-s qtile", text)

    def test_scratchpad_scripts_use_the_default_server(self):
        for name in ("eclient.sh", "eclient-eval.sh", "org-capture.sh"):
            text = (SCRIPTS / name).read_text(encoding="utf-8")
            self.assertIn("emacsclient -a false", text)
            self.assertNotIn("-s qtile", text)

    def test_scratchpad_scripts_pass_balanced_frame_parameters(self):
        cases = {
            "eclient.sh": ("floating", None),
            "eclient-eval.sh": ("floating", "(ibuffer)"),
            "org-capture.sh": ("org-capture", "(org-capture)"),
        }
        with tempfile.TemporaryDirectory() as tmp:
            bin_dir = Path(tmp) / "bin"
            bin_dir.mkdir()
            capture = Path(tmp) / "args"
            fake = bin_dir / "emacsclient"
            fake.write_text(
                "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$CAPTURE\"\n",
                encoding="utf-8",
            )
            fake.chmod(0o755)
            env = {
                **os.environ,
                "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
                "CAPTURE": str(capture),
            }
            for script, (frame_name, eval_form) in cases.items():
                with self.subTest(script=script):
                    capture.unlink(missing_ok=True)
                    command = [str(SCRIPTS / script)]
                    if eval_form is not None:
                        command.append(eval_form)
                    completed = subprocess.run(
                        command,
                        check=False,
                        capture_output=True,
                        text=True,
                        env=env,
                    )
                    self.assertEqual(completed.returncode, 0, completed.stderr)
                    passed = capture.read_text(encoding="utf-8").splitlines()
                    self.assertIn("-a", passed)
                    self.assertEqual(passed[passed.index("-a") + 1], "false")
                    self.assertIn("-n", passed)
                    self.assertIn("-c", passed)
                    self.assertIn("-F", passed)
                    frame_sexp = passed[passed.index("-F") + 1]
                    self.assertEqual(frame_sexp, f'\'(name . "{frame_name}")')
                    self.assertEqual(frame_sexp.count("("), frame_sexp.count(")"))
                    if eval_form is not None:
                        self.assertIn("--eval", passed)
                        self.assertEqual(passed[passed.index("--eval") + 1], eval_form)


if __name__ == "__main__":
    unittest.main()
