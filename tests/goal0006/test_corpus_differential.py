# SPDX-License-Identifier: Apache-2.0
"""Goal 0006: differential corpus under oracle/0006 (≥100 lazy/application cases).

Builds each corpus program at -O0 and -O1, runs with ARGS, and compares stdout
to oracle/0006/expected/<name>-O{0,1}.out. Main.hs is oracle-only (not built).
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

CORPUS = ROOT / "oracle" / "0006" / "corpus"
EXPECTED = ROOT / "oracle" / "0006" / "expected"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 600
MINIMUM = 100


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def programs() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").is_file())


def modules(program: Path) -> list[Path]:
    return sorted(p for p in program.glob("*.hs") if p.name != "Main.hs")


class Corpus(unittest.TestCase):
    def test_at_least_one_hundred_programs(self) -> None:
        self.assertGreaterEqual(len(programs()), MINIMUM, len(programs()))

    def test_every_program_matches_expected_at_both_levels(self) -> None:
        self.assertTrue(DRIVER.is_file())
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for program in programs():
                args = (program / "ARGS").read_text(encoding="utf-8").strip()
                for level in ("-O0", "-O1"):
                    with self.subTest(program=program.name, level=level):
                        out = work / f"{program.name}{level}"
                        r = procgroup.run(
                            [sys.executable, str(DRIVER), "build", "--out", str(out),
                             "--entry", f"{program.name}.entry", level, *map(str, modules(program))],
                            timeout=TIMEOUT)
                        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                        jar = out / "program.jar"
                        self.assertTrue(jar.is_file())
                        run = procgroup.run(
                            [sys.executable, str(DRIVER), "run", str(jar), f"{program.name}.entry", args],
                            timeout=TIMEOUT, capture_output=True, text=True)
                        self.assertEqual(run.returncode, 0, run.stderr)
                        expected = (EXPECTED / f"{program.name}{level}.out").read_text(encoding="utf-8")
                        self.assertEqual(run.stdout, expected)


if __name__ == "__main__":
    unittest.main()
