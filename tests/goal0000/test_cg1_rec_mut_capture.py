# SPDX-License-Identifier: Apache-2.0
"""CG-1: recursive escaping local function values must verify and run.

Fixture lives under the periodic-review evidence tree (not frozen oracle/0006).
Expected outputs were re-captured with the pinned native oracle GHC so the
printed value cannot equal ARGS by inspection (I2-5). Includes the original
self-recursive reproducer R3RecFun (I2-6) beside the mutual-recursion case.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

EVIDENCE = (
    ROOT
    / "oracle"
    / "0000"
    / "evidence"
    / "2026-09-21-review-1334-infra2-cg1"
)
EXPECTED = EVIDENCE / "expected"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 600

FIXTURES = (
    ("RecMutCapture", EVIDENCE / "corpus" / "RecMutCapture"),
    ("R3RecFun", EVIDENCE / "corpus" / "R3RecFun"),
)


def javap_jar(jar: Path) -> str:
    """One ``javap -c -p`` listing of every class in the JAR (I2-2)."""
    with zipfile.ZipFile(jar) as z:
        classes = sorted(
            n[: -len(".class")].replace("/", ".")
            for n in z.namelist()
            if n.endswith(".class")
        )
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = subprocess.run(
        [tool, "-c", "-p", "-classpath", str(jar), *classes],
        capture_output=True,
        text=True,
        check=False,
    )
    assert r.returncode == 0, r.stderr
    return r.stdout


class RecursiveEscapingFun(unittest.TestCase):
    def test_builds_verifies_matches_native_and_emits_seal(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for name, fixture in FIXTURES:
                hs = fixture / f"{name}.hs"
                args = (fixture / "ARGS").read_text(encoding="utf-8").strip()
                self.assertTrue(hs.is_file(), hs)
                for level in ("-O0", "-O1"):
                    exp = (EXPECTED / f"{name}{level}.out").read_text(encoding="utf-8")
                    self.assertNotEqual(
                        exp.strip(),
                        args,
                        f"{name}{level}.out must not equal ARGS (I2-5)",
                    )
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
                            f"{name} {level} build failed:\n{build.stderr[-3000:]}\n{build.stdout[-1000:]}",
                        )
                        jar = out / "program.jar"
                        self.assertTrue(jar.is_file())
                        disasm = javap_jar(jar)
                        self.assertIn(
                            "Method ghcjvm/rts/Pap.unsafeSharingEnv",
                            disasm,
                        )
                        self.assertIn(
                            "Method ghcjvm/rts/Pap.seal",
                            disasm,
                        )
                        seal_at = disasm.find("Pap.seal")
                        store_idxs = [
                            i
                            for i in (
                                disasm.find("aastore"),
                                disasm.find("lastore"),
                                disasm.find("bastore"),
                            )
                            if i >= 0
                        ]
                        self.assertTrue(store_idxs, "expected env element stores")
                        self.assertGreater(
                            seal_at,
                            min(store_idxs),
                            "Pap.seal must follow env element stores",
                        )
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
                        self.assertEqual(run.returncode, 0, run.stderr[-3000:])
                        expected = (EXPECTED / f"{name}{level}.out").read_text(
                            encoding="utf-8"
                        )
                        self.assertEqual(run.stdout, expected)


class Goal0000GateWiring(unittest.TestCase):
    """I2-1: make check / check-report must discover tests/goal0000."""

    def test_makefile_discovers_goal0000(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("goal0000-tests:", text)
        self.assertRegex(text, r"CHECKS :=[\s\S]*goal0000-tests")
        self.assertRegex(text, r"(?m)^check:.*goal0000-tests")


if __name__ == "__main__":
    unittest.main()
