# SPDX-License-Identifier: Apache-2.0
"""HELLO-WIDECHAR-RECUT execution: compiled readWideCharOffAddr# reaches the RTS read.

Builds ``fixtures/WideCharExec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``WideCharExec.entry`` with argument 7. The entry reads element 0 from
the static literal "abcd"# through ``readWideCharOffAddr#`` (verified
present in the emitted JSTG, so the test cannot pass vacuously if GHC
ever drops the call), then adds its Int# argument.

Natively the entry computes 1684234849 + n (the LE bytes of "abcd");
on the JVM the static profile refuses loudly (target-defined: the
readOffAddr family reads live memory, and static-literal support
belongs to the index sibling). The run must therefore fault with
status 4 and exactly the ``Addr.readWideCharOff`` static refusal on
stderr. That fault can only be produced by executing the emitter's
``invokevirtual Addr.readWideCharOff`` against the static operand, so
it proves the lowering is wired end to end; the native-profile value
semantics (LE order, element scaling, zero-extension, unaligned and
edge offsets) are pinned by the WideCharOffAddrRead/Unaligned
conformance twins plus the widechar MemCheck cases.

Single-hunk emitter mutants (committed beside this test, TL-9
precedent), each killed here — replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun:
``fixtures/mutants/widechar-drop-read-call.patch`` (M1: the emitter is
reduced to ``lload(a[1]); lstore(r[0])``, so the lowering never reaches
``Addr.readWideCharOff``) fails both levels with exit 0 and
``stdout='7\n'`` instead of faulting;
``fixtures/mutants/widechar-null-receiver.patch`` (M2: the receiver load
is replaced by null) faults both levels with NullPointerException
instead of the refusal. The mutants live beside this test, not under
``conformance/mutants/``: no addr case can declare ``jvm_entry`` for a
readWideCharOffAddr# observer, so the check-jvm runner could never
report DIFFERENT for them and ``make ready`` would go red (PLUSADDR
precedent). Index-operand mutants
``fixtures/mutants/widechar-index-const0.patch`` (M3: the index load
becomes ``lconst_0``) and
``fixtures/mutants/widechar-index-negated.patch`` (M4: ``lneg`` after
the index load) survive this test — the static profile refuses
before the index is observed — and are killed instead by the
``CompilerAbiCheck`` WHC-1 emit-and-run case (M3: ``ix=2`` reads
``got=50462976``; M4: the negated index faults with
``new offset = -8``), which closes the WC-1 residual.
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
SOURCE = FIXTURES / "WideCharExec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ARG = "7"
WANT_FAULT = "REFUSED: readWideCharOffAddr# on a static Addr# byte region"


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
    work = Path(tempfile.mkdtemp(prefix="widechar-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry="WideCharExec.entry",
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
        if "readWideCharOffAddr#" not in blob:
            raise AssertionError(
                f"readWideCharOffAddr# eliminated from {level} JSTG; test would be vacuous"
            )
        jar = out / "program.jar"
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR],
            "ghcjvm.rts.Main",
            [],
            [str(jar), "WideCharExec.entry", ARG],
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


class WideCharExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_static_read_faults_exact(self) -> None:
        status, out, err = _build_and_launch("-O0")
        self.assertEqual(status, 4, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, "", f"stdout={out!r}")
        self.assertIn(WANT_FAULT, err)

    def test_O1_static_read_faults_exact(self) -> None:
        status, out, err = _build_and_launch("-O1")
        self.assertEqual(status, 4, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, "", f"stdout={out!r}")
        self.assertIn(WANT_FAULT, err)


if __name__ == "__main__":
    unittest.main()
