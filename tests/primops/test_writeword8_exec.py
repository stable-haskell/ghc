# SPDX-License-Identifier: Apache-2.0
"""WRITEWORD8 execution: compiled writeWord8OffAddr# reaches the RTS write.

Builds ``fixtures/WriteWord8Exec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``WriteWord8Exec.entry`` with argument 7. The entry writes the low byte
of its argument at offset 0 of the static literal "abcd"# through
``writeWord8OffAddr#`` (verified present in the emitted JSTG, so the
test cannot pass vacuously if GHC ever drops the call), then returns
its Int# argument.

Natively the entry stores the byte and computes n; on the JVM the
static profile refuses loudly (target-defined: the OffAddr write
family writes live memory). The run must therefore fault with status 4
and exactly the static refusal on stderr. The refusal names
``writeInt8OffAddr#``: the emitter reuses ``Addr.writeInt8Off`` (no
Word8 OffAddr RTS entry point exists; GHC lowers both primops to the
same 8-bit write), so the fault can only be produced by executing the
emitter's ``invokevirtual Addr.writeInt8Off`` against the static
operand, which proves the lowering is wired end to end; the
native-profile value semantics (byte offset, single-byte width, low-8
truncation) are pinned by the WriteWord8OffAddrWrite conformance case
plus the writeword8 MemCheck cases.

Single-hunk emitter mutants (committed beside this test, TL-9
precedent), each killed here — replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun:
``fixtures/mutants/writeword8-drop-write-call.patch`` (M1: the emitter
body is emptied, so the lowering never reaches ``Addr.writeInt8Off``)
fails both levels with exit 0 and ``stdout='7\\n'`` instead of
faulting;
``fixtures/mutants/writeword8-null-receiver.patch`` (M2: the receiver
load is replaced by null) faults both levels with NullPointerException
instead of the refusal;
``fixtures/mutants/writeword8-drop-narrowing.patch`` (M3: the
value-narrowing ``l2i`` is dropped, so a long reaches ``i2b``) fails
both levels at the link load checks (build status 5) with ``fails
verification: Bad type on operand stack ... (integer_type is not
assignable from long2_type)`` instead of compiling. (Dropping ``i2b``
alone survives legitimately: the verifier accepts an int for a byte
method parameter and the low-8 store is unchanged, so that variant is
not committed; the s2b class-bytes golden pins the ``l2i+i2b``
sequence instead.) The mutants live beside this test, not under
``conformance/mutants/``: no addr case can declare ``jvm_entry`` for a
writeWord8OffAddr# observer, so the check-jvm runner could never
report DIFFERENT for them and ``make ready`` would go red (PLUSADDR
precedent).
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
SOURCE = FIXTURES / "WriteWord8Exec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ARG = "7"
WANT_FAULT = "REFUSED: writeInt8OffAddr# on a static Addr# byte region"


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
    work = Path(tempfile.mkdtemp(prefix="writeword8-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry="WriteWord8Exec.entry",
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
        if "writeWord8OffAddr#" not in blob:
            raise AssertionError(
                f"writeWord8OffAddr# eliminated from {level} JSTG; test would be vacuous"
            )
        jar = out / "program.jar"
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR],
            "ghcjvm.rts.Main",
            [],
            [str(jar), "WriteWord8Exec.entry", ARG],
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


class WriteWord8Exec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_static_write_faults_exact(self) -> None:
        status, out, err = _build_and_launch("-O0")
        self.assertEqual(status, 4, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, "", f"stdout={out!r}")
        self.assertIn(WANT_FAULT, err)

    def test_O1_static_write_faults_exact(self) -> None:
        status, out, err = _build_and_launch("-O1")
        self.assertEqual(status, 4, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, "", f"stdout={out!r}")
        self.assertIn(WANT_FAULT, err)


if __name__ == "__main__":
    unittest.main()
