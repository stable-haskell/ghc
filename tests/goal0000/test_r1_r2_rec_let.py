# SPDX-License-Identifier: Apache-2.0
"""R-1/R-2: recursive let (mixed thunk↔fun-value, asymmetric mutual fun-values).

Failing-first on the parent of the lowering (base without pre-register /
two-pass Admission): RecMix and RecFun-shaped programs exit 5 with the
audit refusal texts recorded under
``oracle/0000/evidence/2026-09-23-r1-r2-rec/red/``. On this tip they build
and print the native-matching values.

RecFunOdd (args 5 → 58) is the RL-2 discriminator: a wrong-sibling Pap
env fill yields 32000 while the old always-1 RecFun stays green.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

EVIDENCE = ROOT / "oracle" / "0000" / "evidence" / "2026-09-23-r1-r2-rec"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 600

# Tip GREEN corpus (also under conformance/letrec/).
CASES = (
    ("RecMix", ROOT / "conformance" / "letrec" / "RecMix" / "RecMix.hs", "7", "12"),
    (
        "RecFunOdd",
        ROOT / "conformance" / "letrec" / "RecFunOdd" / "RecFunOdd.hs",
        "5",
        "58",
    ),
)

RED_MARKERS = (
    (
        EVIDENCE / "red" / "RecMix-O0.log",
        "free variable g#0 of thunk t#0 is not in scope",
    ),
    (
        EVIDENCE / "red" / "RecFun-O0.log",
        "free variable ev#0 of function value od#0 is not bound",
    ),
)


class RecLetRegression(unittest.TestCase):
    def test_parent_red_logs_preserve_refusal_shapes(self) -> None:
        for path, needle in RED_MARKERS:
            with self.subTest(log=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertIn(needle, text)
                self.assertIn("exit=5", text)

    def test_tip_builds_and_prints_native_values(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for name, hs, args, expected in CASES:
                self.assertTrue(hs.is_file(), hs)
                for level in ("-O0", "-O1"):
                    with self.subTest(name=name, level=level):
                        out = work / f"{name}{level}"
                        build = procgroup.run(
                            [
                                sys.executable,
                                str(DRIVER),
                                "build",
                                "--out",
                                str(out),
                                "--entry",
                                f"{name}.entry",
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
                            f"{name} {level} build failed:\n"
                            f"{build.stderr[-3000:]}\n{build.stdout[-1000:]}",
                        )
                        jar = out / "program.jar"
                        self.assertTrue(jar.is_file(), jar)
                        run = procgroup.run(
                            [
                                sys.executable,
                                str(DRIVER),
                                "run",
                                str(jar),
                                f"{name}.entry",
                                args,
                                "--jvm",
                                "-Xverify:all",
                            ],
                            timeout=TIMEOUT,
                            capture_output=True,
                            text=True,
                        )
                        self.assertEqual(
                            run.returncode,
                            0,
                            f"{name} {level} run failed:\n"
                            f"{run.stderr[-2000:]}\n{run.stdout[-500:]}",
                        )
                        self.assertEqual(
                            run.stdout.strip(),
                            expected,
                            f"{name} {level}: want {expected}, got {run.stdout!r}",
                        )


if __name__ == "__main__":
    unittest.main()
