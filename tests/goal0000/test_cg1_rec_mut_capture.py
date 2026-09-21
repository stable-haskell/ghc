# SPDX-License-Identifier: Apache-2.0
"""CG-1: recursive escaping local function values must verify and run.

Fixture lives under the periodic-review evidence tree (not frozen oracle/0006).
Expected outputs were captured with the pinned native oracle GHC in a commit
that precedes the Pap sharingEnv lowering.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

FIXTURE = (
    ROOT
    / "oracle"
    / "0000"
    / "evidence"
    / "2026-09-21-review-1334-infra2-cg1"
    / "corpus"
    / "RecMutCapture"
)
EXPECTED = (
    ROOT
    / "oracle"
    / "0000"
    / "evidence"
    / "2026-09-21-review-1334-infra2-cg1"
    / "expected"
)
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 600


class RecursiveEscapingFun(unittest.TestCase):
    def test_builds_verifies_and_matches_native(self) -> None:
        hs = FIXTURE / "RecMutCapture.hs"
        args = (FIXTURE / "ARGS").read_text(encoding="utf-8").strip()
        self.assertTrue(hs.is_file(), hs)
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for level in ("-O0", "-O1"):
                with self.subTest(level=level):
                    out = work / f"out{level}"
                    build = procgroup.run(
                        [
                            sys.executable,
                            str(DRIVER),
                            "build",
                            "--out",
                            str(out),
                            "--entry",
                            "RecMutCapture.entry",
                            level,
                            str(hs),
                        ],
                        timeout=TIMEOUT,
                        capture_output=True,
                        text=True,
                    )
                    self.assertEqual(
                        build.returncode,
                        0,
                        f"{level} build failed:\n{build.stderr[-3000:]}\n{build.stdout[-1000:]}",
                    )
                    jar = out / "program.jar"
                    self.assertTrue(jar.is_file())
                    run = procgroup.run(
                        [
                            sys.executable,
                            str(DRIVER),
                            "run",
                            str(jar),
                            "RecMutCapture.entry",
                            args,
                            "--jvm",
                            "-Xverify:all",
                        ],
                        timeout=TIMEOUT,
                        capture_output=True,
                        text=True,
                    )
                    self.assertEqual(run.returncode, 0, run.stderr[-3000:])
                    expected = (EXPECTED / f"RecMutCapture{level}.out").read_text(
                        encoding="utf-8"
                    )
                    self.assertEqual(run.stdout, expected)


if __name__ == "__main__":
    unittest.main()
