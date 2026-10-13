# SPDX-License-Identifier: Apache-2.0
"""W2-R3 ADDR-ARITH execution: compiled minusAddr#/remAddr# address arithmetic.

Builds ``fixtures/addrarith/AddrArithEntry.hs`` (+ ``AddrArithSlice.hs``)
through the real pipeline (frontend -> jstg2 -> compiler -> jar) at -O0
and -O1 and launches ``AddrArithEntry.entry`` for arguments 0-40. Both
primops are verified present in the emitted JSTG, so the test cannot pass
vacuously if GHC ever drops a call.

Native/JVM value equivalence on the covered shapes: the pinned oracle GHC
(9.14 rev 2c2ebfa8) compiles ``NativeMain.hs`` at -O0 and -O1 to
byte-identical output (sha256 5ca759abd09b2d6e, 41 lines); the entry arms
reproduce all case values (41/41 verified), and the JVM matches the native
arms exactly at both levels (sha256 44c9f3f39dcda591).

Bounds: the corpus covers same-owner null-relative diffs (incl wraparound)
and positive-modulus unsigned rems (incl high-bit tokens). Static,
cross-owner, by-zero, and negative-modulus inputs are NOT byte-compared
(native defines/crashes/diverges while the JVM REFUSEs per pre-existing
Addr contracts); those arms are pinned by AddrArithCheck instead. A --io
Main cannot link yet (Show/putStrLn need ghc-internal units outside the
program; startup-hello scope), hence the entry-style corpus.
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

FIXTURES = Path(__file__).resolve().parent / "fixtures" / "addrarith"
SOURCES = [FIXTURES / "AddrArithSlice.hs", FIXTURES / "AddrArithEntry.hs"]
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ENTRY = "AddrArithEntry.entry"
NAMES = ("minusAddr#", "remAddr#")
WANT = (
    "0\n", "5\n", "-5\n", "0\n", "4\n", "-4\n",
    "-7\n", "7\n", "0\n", "1000007\n", "-1000007\n", "9223372036854775807\n",
    "-9223372036854775807\n", "9223372036854775807\n", "-9223372036854775807\n", "0\n", "0\n", "-1\n",
    "1\n", "-2\n", "2\n", "0\n", "0\n", "0\n",
    "2\n", "1\n", "2\n", "1\n", "16\n", "1\n",
    "0\n", "9223372036854775806\n", "0\n", "0\n", "0\n", "0\n",
    "3\n", "1\n", "15\n", "2\n", "1\n",
)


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


def _build_and_run(level: str) -> tuple[tuple[int, str, str], ...]:
    work = Path(tempfile.mkdtemp(prefix="addrarith-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry=ENTRY,
            opt=level,
            modules=[str(s) for s in SOURCES],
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
        for name in NAMES:
            if name not in blob:
                raise AssertionError(
                    f"{name} eliminated from {level} JSTG; test would be vacuous"
                )
        jar = out / "program.jar"
        return tuple(_launch(jar, str(i)) for i in range(41))
    finally:
        shutil.rmtree(work, ignore_errors=True)


class AddrArithExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def _check_level(self, level: str) -> None:
        runs = _build_and_run(level)
        for i, (status, out, err) in enumerate(runs):
            self.assertEqual(status, 0, f"arg {i}: stdout={out!r} stderr={err[-2000:]}")
            self.assertEqual(out, WANT[i], f"arg {i}: stdout={out!r}")

    def test_O0_entry_values(self) -> None:
        self._check_level("-O0")

    def test_O1_entry_values(self) -> None:
        self._check_level("-O1")


if __name__ == "__main__":
    unittest.main()
