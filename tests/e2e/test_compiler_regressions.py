# SPDX-License-Identifier: Apache-2.0
"""Compiler regressions found by the periodic review of c6d5c74d (review-1215).

These run the frontend, the compiler and the launcher directly, without the
driver or the validator, so a failure points at the compiler or the runtime.

- A1: an admitted function that calls a refused function of the same module
  crashed the compiler with a NullPointerException, where ADR 0012 section 8
  requires a per-binding refusal. A reachable call must be refused at link;
  an unreachable one must link and run.
- A2: a non-allocating loop that GHC turns into a recursive join point never
  polled, and neither did mutual tail recursion between top-level functions
  (ADR 0012 section 5). Each must yield at least once per fuel interval,
  counted by the runtime.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "review-1215"
CORPUS = ROOT / "oracle" / "0022" / "corpus"
EXPECTED = ROOT / "oracle" / "0022" / "expected"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def compile_program(work: Path, sources: list[Path], level: str) -> tuple[subprocess.CompletedProcess, Path, Path]:
    """Frontend then compiler. Returns the compiler's result, the JAR path and the document directory."""
    src, docs = work / "src", work / "jstg"
    src.mkdir(parents=True)
    for s in sources:
        shutil.copy(s, src / s.name)
    fe = procgroup.run([str(FRONTEND), "--jstg-out", str(docs), level, "-no-link", "-outputdir", str(work / "ghc"),
                         *[s.name for s in sources]], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if fe.returncode != 0:
        raise AssertionError(f"frontend failed:\n{fe.stderr}")
    jar = work / "program.jar"
    c = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]), "ghcjvm.compiler.Main",
                        "--jar", str(jar), *sorted(str(p) for p in docs.glob("*.jstg.json"))],
                       capture_output=True, text=True, timeout=TIMEOUT)
    return c, jar, docs


def launch(jar: Path, entry: str, n: str, *options: str) -> subprocess.CompletedProcess:
    return procgroup.run([java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", *options, str(jar), entry, n],
                          capture_output=True, text=True, timeout=TIMEOUT)


def yields(r: subprocess.CompletedProcess) -> int:
    m = re.search(r"yields=(\d+)", r.stderr)
    if m is None:
        raise AssertionError(f"no yield count in:\n{r.stderr}")
    return int(m.group(1))


class RefusedCallee(unittest.TestCase):
    def test_a_reachable_call_of_a_refused_function_is_refused_at_link(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / "R1Refused" / "R1Refused.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "R1Refused.entry", "5")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("link refused", r.stderr)
                self.assertIn("foreign operation labs", r.stderr)
                self.assertEqual(r.stdout, "")

    def test_an_unreachable_call_of_a_refused_function_links_and_runs(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / "R1Unreached" / "R1Unreached.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "R1Unreached.entry", "41")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "42\n")


class BackedgePolls(unittest.TestCase):
    N = 1_000_000
    FUEL = 1000

    def test_a_recursive_join_point_loop_yields_per_fuel_interval(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "R2JoinLoop" / "R2JoinLoop.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                text = (docs / "R2JoinLoop.jstg.json").read_text(encoding="utf-8")
                self.assertRegex(text, r'"e":"let-no-escape","rec":true', "the fixture no longer produces a recursive join point")
                r = launch(jar, "R2JoinLoop.entry", str(self.N), "--stats", "--fuel", str(self.FUEL))
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, f"{sum(i % 7 for i in range(self.N))}\n")
                self.assertGreaterEqual(yields(r), self.N // self.FUEL)

    def test_mutual_tail_recursion_yields_per_fuel_interval(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [CORPUS / "S05Mutual" / "S05Mutual.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "S05Mutual.entry", str(self.N), "--stats", "--fuel", str(self.FUEL))
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout.encode(), (EXPECTED / f"S05Mutual{level}.out").read_bytes())
                self.assertGreaterEqual(yields(r), self.N // self.FUEL)


if __name__ == "__main__":
    unittest.main()
