# SPDX-License-Identifier: Apache-2.0
"""HELLO-NODUPLICATE execution: compiled noDuplicate# runs the no-op lowering.

Builds ``fixtures/NoDupExec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``NoDupExec.entry`` with argument 7. The entry threads the real-world
state token through ``noDuplicate#`` (verified present in the emitted
JSTG, so the test cannot pass vacuously if GHC ever drops the call),
then computes n *# 2# +# 1#; the run must exit 0 printing 15. That
value can only be produced by executing past the barrier application,
so it proves the void->void lowering preserves program order and the
entry result, matching the native n_caps == 1 fast path (which the
NoDupBarrier/NoDupChain conformance twins evidence differentially).
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))

sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

FIXTURES = Path(__file__).resolve().parent / "fixtures"
SOURCE = FIXTURES / "NoDupExec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ARG = "7"
WANT = "15"


def _ensure_toolchain() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file() and FRONTEND.is_file():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "frontend", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(
            f"make frontend jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}"
        )


def _build_and_launch(level: str) -> tuple[int, str, str]:
    work = Path(tempfile.mkdtemp(prefix="noduplicate-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry="NoDupExec.entry",
            opt=level,
            modules=[str(SOURCE)],
            timeout=300,
            initial_unique=None,
            unique_increment=None,
            steps=None,
        )
        rc = ghc_jvm.build(ns)
        if rc != 0:
            raise AssertionError(f"ghc_jvm build {level} failed with status {rc}")
        docs = sorted((out / "jstg").glob("*.jstg.json"))
        blob = "".join(p.read_text(encoding="utf-8") for p in docs)
        if "noDuplicate#" not in blob:
            raise AssertionError(
                f"noDuplicate# eliminated from {level} JSTG; test would be vacuous"
            )
        jar = out / "program.jar"
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR],
            "ghcjvm.rts.Main",
            [],
            [str(jar), "NoDupExec.entry", ARG],
            [jar],
            timeout=120,
            cpu_seconds=240,
        )
        if record.ended is not None:
            raise AssertionError(f"JVM run ended by the {record.ended}")
        err = record.stderr.decode("utf-8", "replace") if record.stderr else ""
        outs = record.stdout.decode("utf-8", "replace") if record.stdout else ""
        if isinstance(outs, bytes):
            outs = outs.decode("utf-8", "replace")
        return record.status, outs, err
    finally:
        shutil.rmtree(work, ignore_errors=True)


class NoDuplicateExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_barrier_runs_past(self) -> None:
        status, out, err = _build_and_launch("-O0")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), WANT, f"stdout={out!r} stderr={err[-1000:]}")

    def test_O1_barrier_runs_past(self) -> None:
        status, out, err = _build_and_launch("-O1")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), WANT, f"stdout={out!r} stderr={err[-1000:]}")


if __name__ == "__main__":
    unittest.main()
