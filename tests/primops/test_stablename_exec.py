# SPDX-License-Identifier: Apache-2.0
"""HELLO-STABLENAME execution: compiled makeStableName# names by identity.

Builds ``fixtures/StableExec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``StableExec.entry`` twice per level. Argument 0 names the same pair
twice and reads toInt-equality plus 100 (prints ``101``); argument 7
names two same-payload distinct pairs plus 200 (prints ``200``). Both
primops are verified present in the emitted JSTG, so the test cannot pass
vacuously if GHC ever drops either call.

Natively the entry computes the same values (the StableSelf corpus twin
agrees on both polarities through the same primop shapes); on the JVM the
StableTable memoizes per object identity. This is a true native/JVM value
equivalence on the covered shapes. The pre/post-eval split stays out of
this entry (both namings of each object happen with no evaluation between
them); it is pinned instead by the StableEval corpus differential and the
sname-ind-preeval-differs MemCheck case.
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
SOURCE = FIXTURES / "StableExec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ENTRY = "StableExec.entry"
WANT_SELF = "101\n"
WANT_PAIR = "200\n"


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


def _launch(jar: Path, arg: str) -> tuple[int, str, str]:
    record = ghc_jvm.launch(
        [ghc_jvm.RTS_JAR],
        "ghcjvm.rts.Main",
        [],
        [str(jar), ENTRY, arg],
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


def _build_and_run(level: str) -> tuple[tuple[int, str, str], tuple[int, str, str]]:
    work = Path(tempfile.mkdtemp(prefix="stablename-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry=ENTRY,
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
        for primop in ("makeStableName#", "stableNameToInt#"):
            if primop not in blob:
                raise AssertionError(
                    f"{primop} eliminated from {level} JSTG; test would be vacuous"
                )
        jar = out / "program.jar"
        return _launch(jar, "0"), _launch(jar, "7")
    finally:
        shutil.rmtree(work, ignore_errors=True)


class StableNameExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_entry_values(self) -> None:
        (s0, out0, err0), (s7, out7, err7) = _build_and_run("-O0")
        self.assertEqual(s0, 0, f"stdout={out0!r} stderr={err0[-2000:]}")
        self.assertEqual(out0, WANT_SELF, f"stdout={out0!r}")
        self.assertEqual(s7, 0, f"stdout={out7!r} stderr={err7[-2000:]}")
        self.assertEqual(out7, WANT_PAIR, f"stdout={out7!r}")

    def test_O1_entry_values(self) -> None:
        (s0, out0, err0), (s7, out7, err7) = _build_and_run("-O1")
        self.assertEqual(s0, 0, f"stdout={out0!r} stderr={err0[-2000:]}")
        self.assertEqual(out0, WANT_SELF, f"stdout={out0!r}")
        self.assertEqual(s7, 0, f"stdout={out7!r} stderr={err7[-2000:]}")
        self.assertEqual(out7, WANT_PAIR, f"stdout={out7!r}")


if __name__ == "__main__":
    unittest.main()
