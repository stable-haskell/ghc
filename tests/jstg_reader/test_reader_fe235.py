# SPDX-License-Identifier: Apache-2.0
"""FE-2 / FE-3 / FE-5: Java JSTG Reader reads fields; Admission refuses per binding.

Review blockers J9-1..J9-5 (W0.9 r2):
* FE-2 — read vec/foreign/primcall/label/rubbish/con-ticks into the model;
  fail closed only on malformed values; Admission refuses per binding.
* FE-3 — unknown ``requires`` → ``V2.4`` document refusal; known-but-unsupported
  carried on ``Doc.requires()`` for Admission (``Features`` closed set).
* FE-5 — ``V6.2`` non-empty ``arg_reps`` refused with diagnostic id.

Harness: ``tests/jstg_reader/ReaderFe235Harness.java`` (not under ``jvm/*/test``,
so ``tests.foundation.test_java_test_classes_are_gated`` stays green).

W0.3 obligation (do not edit Makefile here): add a ``check``-reachable target
``jstg-reader-check`` that runs this module, e.g.::

    jstg-reader-check: ## W0.9 FE-2/3/5 reader/admission suite
            @$(MAKE) --no-print-directory jvm
            @$(PYTHON) -m unittest discover -s tests/jstg_reader -v

and list it among ``CHECKS`` / ``check`` prerequisites.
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
                timeout=120,
            )
            self.assertEqual(
                r.returncode,
                0,
                f"stdout:\n{r.stdout[-4000:]}\nstderr:\n{r.stderr[-4000:]}",
            )
            self.assertIn("ok ReaderFe235Harness", r.stdout)


if __name__ == "__main__":
    unittest.main()
