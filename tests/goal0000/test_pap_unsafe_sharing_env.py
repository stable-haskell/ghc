# SPDX-License-Identifier: Apache-2.0
"""I3-5: Pap.unsafeSharingEnv is compiled by `make jvm` and must be executed.

Modelled on tests/goal0005/test_live_extent_scan.py. `make goal0000-tests`
also invokes the class directly so a Makefile target names it.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class PapUnsafeSharingEnv(unittest.TestCase):
    def test_sharing_path_is_executed(self) -> None:
        self.assertTrue(RTS_CLASSES.is_dir() and TEST_CLASSES.is_dir(), "run `make jvm` first")
        r = procgroup.run(
            [
                java(),
                "-cp",
                os.pathsep.join([str(RTS_CLASSES), str(TEST_CLASSES)]),
                "ghcjvm.rts.PapUnsafeSharingEnvTest",
            ],
            timeout=60,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("ok PapUnsafeSharingEnvTest", r.stdout.splitlines())


if __name__ == "__main__":
    unittest.main()
