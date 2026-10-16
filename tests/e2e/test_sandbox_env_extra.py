# SPDX-License-Identifier: Apache-2.0
"""Focused tests for `jvm_sandbox.launch(env_extra=...)` (demo leg 06 seam).

The sandboxed child env is fixed (PATH/LC_ALL/TMPDIR, HOME unset) and
the pinned JDK 25 crashes with HOME unset, so `launch` accepts an
allowlisted `env_extra` (HOME only). These legs run the `sandbox=False`
path (no `sandbox-exec` needed): merge-over-inherited is observable,
and non-allowlisted names refuse loudly. The sandboxed merge itself is
covered by demo leg 06 (outer sandbox).
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402


class Literals(unittest.TestCase):
    def test_dir_literal_stays_literal(self) -> None:
        text = jvm_sandbox.profile(
            Path("/w/work"), Path("/j/bin/java"), [Path("/r/rts.jar")],
            Path("/j"), literals=(Path("/owned/cwd"),))
        self.assertIn('(allow file-read* (literal "/owned/cwd"))', text)
        self.assertNotIn('subpath "/owned/cwd"', text)

    def test_readable_dirs_still_subpath(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="lit-") as tmp:
            text = jvm_sandbox.profile(
                Path("/w/work"), Path("/j/bin/java"), [Path(tmp)],
                Path("/j"))
            self.assertIn(f'(allow file-read* (subpath "{tmp}"))', text)

    def test_unsafe_literal_refuses(self) -> None:
        with self.assertRaises(jvm_sandbox.UnsafePath):
            jvm_sandbox.profile(
                Path("/w/work"), Path("/j/bin/java"),
                [Path("/r/rts.jar")], Path("/j"),
                literals=(Path('/owned/cw"d'),))


class EnvExtra(unittest.TestCase):
    def test_home_extra_reaches_child_unsandboxed(self) -> None:
        rec = jvm_sandbox.launch(
            ["/bin/sh", "-c", "printf '%s' \"$HOME\""], readable=[],
            timeout=60.0, cpu_seconds=60, jdk=None, sandbox=False,
            env_extra={"HOME": "/owned/demo-home"})
        self.assertIsNone(rec.ended)
        self.assertEqual(rec.status, 0)
        self.assertEqual(rec.stdout, b"/owned/demo-home")

    def test_absent_extra_inherits(self) -> None:
        rec = jvm_sandbox.launch(
            ["/bin/sh", "-c", "printf '%s' \"$HOME\""], readable=[],
            timeout=60.0, cpu_seconds=60, jdk=None, sandbox=False)
        self.assertIsNone(rec.ended)
        self.assertEqual(rec.status, 0)
        self.assertEqual(rec.stdout, os.environ.get("HOME", "").encode())

    def test_non_allowlisted_name_refuses(self) -> None:
        with self.assertRaises(ValueError):
            jvm_sandbox.launch(
                ["/bin/sh", "-c", "true"], readable=[],
                timeout=60.0, cpu_seconds=60, jdk=None, sandbox=False,
                env_extra={"LD_PRELOAD": "/tmp/evil.so"})


if __name__ == "__main__":
    unittest.main()
