# SPDX-License-Identifier: Apache-2.0
"""FE-2 / FE-3 / FE-5: Java JSTG Reader reads fields; Admission refuses per binding.

W0.9-r2 must-precede repairs (J9R-1..3):
* J9R-1 — bound vec count parse; typed V8.1 Refused on overflow (not exit 1).
* J9R-2 — escape-from-gate pattern rejected; harness stays in tests/jstg_reader;
  integrate only with W0.3-r3 ``jstg-reader-check`` (see
  ``oracle/0000/evidence/2026-09-22-w0.9-r2-repair/J9R-2-WIRING.md``).
* J9R-3 — Features.unsupportedDeclared drives Admission.needFeature;
  SUPPORTED is the closed implemented set (empty until wired). FE-3 mechanism
  live; do not claim all features supported.

Harness: ``tests/jstg_reader/ReaderFe235Harness.java``.

W0.3-r3 obligation (do not edit Makefile here): add ``jstg-reader-check`` to
``CHECKS`` / ``check``, and widen the suite guard to ``tests/*``.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "jstg2" / "fixtures"
HARNESS_SRC = Path(__file__).resolve().parent / "ReaderFe235Harness.java"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"


def _java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def _javac() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "javac") if home else "javac"


def _ensure_jars() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(f"make jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}")


class ReaderFe235(unittest.TestCase):
    def test_reader_fe235_harness(self) -> None:
        _ensure_jars()
        self.assertTrue(HARNESS_SRC.is_file(), HARNESS_SRC)
        self.assertTrue(FIXTURES.is_dir(), FIXTURES)
        with tempfile.TemporaryDirectory(dir=os.environ.get("TMPDIR") or None) as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            # Package path expected by javac for ghcjvm.compiler.ReaderFe235Harness.
            pkg = out / "ghcjvm" / "compiler"
            pkg.mkdir(parents=True)
            staged = pkg / "ReaderFe235Harness.java"
            staged.write_text(HARNESS_SRC.read_text(encoding="utf-8"), encoding="utf-8")
            cp = os.pathsep.join(str(p) for p in (COMPILER_JAR, RTS_JAR))
            c = subprocess.run(
                [_javac(), "--release", "25", "-cp", cp, "-d", str(out), str(staged)],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(c.returncode, 0, c.stderr[-4000:])
            run_cp = os.pathsep.join(str(p) for p in (out, COMPILER_JAR, RTS_JAR))
            r = subprocess.run(
                [_java(), "-cp", run_cp, "ghcjvm.compiler.ReaderFe235Harness", str(FIXTURES)],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=600,
            )
            self.assertEqual(
                r.returncode,
                0,
                f"stdout:\n{r.stdout[-4000:]}\nstderr:\n{r.stderr[-4000:]}",
            )
            self.assertIn("ok ReaderFe235Harness", r.stdout)


if __name__ == "__main__":
    unittest.main()
