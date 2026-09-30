# SPDX-License-Identifier: Apache-2.0
"""HELLO-EQADDR-RECUT execution: compiled eqAddr# computes pointer equality.

Builds ``fixtures/EqAddrExec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``EqAddrExec.entry`` three times per level. Argument 0 selects
self-equality of "ab"# plus 100 (prints ``101``); argument 7 selects
distinct-bytes "ab"# vs "cd"# plus 200 (prints ``200``); argument 9
selects identical-literal "ab"# vs "ab"# plus 300 (prints ``301`` on
the JVM at both levels: EQ-1). The primop is verified present in the
emitted JSTG, so the test cannot pass vacuously if GHC ever drops the
call.

Natively the 0/7 arms compute the same values (EqAddrStatic corpus
twins: self-eq 1, distinct-bytes 0); on the JVM the static profile
computes (owner identity plus token). This is a true native/JVM value
equivalence on the covered shapes. The identical-literal arm is the
EQ-1 target-defined divergence: native prints ``300`` at -O0 (distinct
objects) and ``301`` at -O1 (GHC merges them; EqAddrIdentical corpus
twins), while the JVM prints ``301`` at both levels (content-keyed
interning). The null-adjacent shapes stay out of the compiled
equivalence (the nullAddr# literal is refused at admission; EQ-2 is
its own WP), and are pinned at the RTS level by the eqaddr-* MemCheck
cases instead.

Single-hunk emitter mutants (committed beside this test, TL-9
precedent), each killed here — replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun (all four retargeted to
``EqAddrFamily.java`` in this re-cut):
``fixtures/mutants/eqaddr-drop-eq-call.patch`` (M1: the emitter is
reduced to a constant-0 load, so the result is always 0) fails the 101
arm with ``100``; ``fixtures/mutants/eqaddr-null-first.patch`` (M2:
first operand replaced by null) faults with NullPointerException;
``fixtures/mutants/eqaddr-dup-first.patch`` (M3: the second load
reads the first operand again, so every pair compares equal) fails
the 200 arm with ``201`` — this is the WC-1-class kill proving the
second operand is observed;
``fixtures/mutants/eqaddr-flip-branch.patch`` (M4: ``ifeq`` for
``ifne``) fails both arms with the values swapped. The mutants live
beside this test, not under ``conformance/mutants/``: no addr case
can declare ``jvm_entry`` for an Addr# observer, so the check-jvm
runner could never report DIFFERENT for them and ``make ready`` would
go red (PLUSADDR precedent).
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
import tomllib
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))

sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

FIXTURES = Path(__file__).resolve().parent / "fixtures"
SOURCE = FIXTURES / "EqAddrExec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
IDENTICAL_TOML = ROOT / "conformance" / "addr" / "EqAddrIdentical" / "TEST.toml"

ENTRY = "EqAddrExec.entry"
WANT_SELF = "101\n"
WANT_PAIR = "200\n"
WANT_IDENTICAL = "301\n"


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
    work = Path(tempfile.mkdtemp(prefix="eqaddr-exec-"))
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
        if "eqAddr#" not in blob:
            raise AssertionError(
                f"eqAddr# eliminated from {level} JSTG; test would be vacuous"
            )
        jar = out / "program.jar"
        return _launch(jar, "0"), _launch(jar, "7"), _launch(jar, "9")
    finally:
        shutil.rmtree(work, ignore_errors=True)


class EqAddrExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_entry_values(self) -> None:
        (s0, out0, err0), (s7, out7, err7), (s9, out9, err9) = _build_and_run("-O0")
        self.assertEqual(s0, 0, f"stdout={out0!r} stderr={err0[-2000:]}")
        self.assertEqual(out0, WANT_SELF, f"stdout={out0!r}")
        self.assertEqual(s7, 0, f"stdout={out7!r} stderr={err7[-2000:]}")
        self.assertEqual(out7, WANT_PAIR, f"stdout={out7!r}")
        self.assertEqual(s9, 0, f"stdout={out9!r} stderr={err9[-2000:]}")
        self.assertEqual(out9, WANT_IDENTICAL, f"stdout={out9!r}")

    def test_O1_entry_values(self) -> None:
        (s0, out0, err0), (s7, out7, err7), (s9, out9, err9) = _build_and_run("-O1")
        self.assertEqual(s0, 0, f"stdout={out0!r} stderr={err0[-2000:]}")
        self.assertEqual(out0, WANT_SELF, f"stdout={out0!r}")
        self.assertEqual(s7, 0, f"stdout={out7!r} stderr={err7[-2000:]}")
        self.assertEqual(out7, WANT_PAIR, f"stdout={out7!r}")
        self.assertEqual(s9, 0, f"stdout={out9!r} stderr={err9[-2000:]}")
        self.assertEqual(out9, WANT_IDENTICAL, f"stdout={out9!r}")


class EqAddrIdenticalNoJvmEntry(unittest.TestCase):
    def test_identical_case_has_no_jvm_entry(self) -> None:
        """EQ-1 trap guard: addr/EqAddrIdentical must never gain a plain
        jvm_entry (at -O0 check-jvm would report DIFFERENT and invite an
        INV-TEST-003 edit of the expected output)."""
        with IDENTICAL_TOML.open("rb") as fh:
            data = tomllib.load(fh)
        self.assertNotIn("jvm_entry", data)


if __name__ == "__main__":
    unittest.main()
