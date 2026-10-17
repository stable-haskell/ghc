# SPDX-License-Identifier: Apache-2.0
"""PRIMOP-FAM-READWORD8 execution: compiled readWord8OffAddr# reaches the RTS read.

Builds ``fixtures/ReadWord8Exec.hs`` through the real pipeline
(frontend -> jstg2 -> compiler -> jar) at -O0 and -O1 and launches
``ReadWord8Exec.entry`` with argument 7. The entry reads element 0 from
the static literal "abcd"# through ``readWord8OffAddr#`` (verified
present in the emitted JSTG, so the test cannot pass vacuously if GHC
ever drops the call), then adds its Int# argument.

Natively the entry computes 97 + n (byte 'a'); on the JVM the static
1-byte read is served as an immutable load (H2b seven-op adoption:
the refusal made legal static-literal byte reads unrepresentable).
The run must therefore exit 0 with exactly the native bytes on
stdout and empty stderr. That value can only be produced by
executing the emitter's ``invokevirtual Addr.readInt8Off`` against the
static operand, so it proves the lowering is wired end to end; the
native-profile value semantics (index==offset, base+index composition,
zero-extension) are pinned by the Word8OffAddrRead/Offset conformance
twins, the readword8 MemCheck cases, and the emit-run test. The
superseded fault-4 refusal (status 4, empty stdout, ``REFUSED:
readInt8OffAddr# on a static Addr# byte region``) is retained as
RED evidence in the goal record; it was a specified candidate
limitation, never an independent native oracle.

Single-hunk emitter mutants (committed beside this test, TL-9
precedent), each killed here or in the emit-run test — replay with
``patch -p1`` in a scratch export, rebuild the jars, rerun:
``fixtures/mutants/readword8-drop-read-call.patch`` (M1: the emitter is
reduced to ``lload(a[1]); lstore(r[0])``, so the lowering never reaches
``Addr.readInt8Off``) fails both levels with exit 0 and ``stdout='7\\n'``
instead of the native bytes;
``fixtures/mutants/readword8-null-receiver.patch`` (M2: the receiver load
is replaced by null) faults both levels with NullPointerException
instead of producing the native bytes. The mutants live beside this test, not under
``conformance/mutants/``: no addr case can declare ``jvm_entry`` for a
readWord8OffAddr# observer, so the check-jvm runner could never report
DIFFERENT for them and ``make ready`` would go red (PLUSADDR precedent).
Index-operand mutant ``fixtures/mutants/readword8-index-const0.patch``
(M3: the index load becomes ``lconst_0``) survives this test — the
served static byte at index 0 is identical to the argument-7 result
— and is killed instead by the readword8 emit-run test
(M3: probe exits 1 with ``FAIL emitrun-ix-2: ix=2``), which closes
the WC-1-style residual.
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
SOURCE = FIXTURES / "ReadWord8Exec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

ARG = "7"
# Unchanged native result: byte 'a' (97) + 7 = 104, empty stderr, exit 0.
# The static 1-byte read is served (H2b); the superseded fault-4 refusal
# text is retained as RED evidence in the module docstring and goal record.
WANT_OUT = "104\n"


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
    work = Path(tempfile.mkdtemp(prefix="readword8-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry="ReadWord8Exec.entry",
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
        if "readWord8OffAddr#" not in blob:
            raise AssertionError(
                f"readWord8OffAddr# eliminated from {level} JSTG; test would be vacuous"
            )
        jar = out / "program.jar"
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR],
            "ghcjvm.rts.Main",
            [],
            [str(jar), "ReadWord8Exec.entry", ARG],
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


class ReadWord8Exec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def test_O0_static_read_matches_native(self) -> None:
        status, out, err = _build_and_launch("-O0")
        self.assertEqual(status, 0, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, WANT_OUT, f"stdout={out!r}")
        self.assertEqual(err, "", f"stderr={err[-2000:]}")

    def test_O1_static_read_matches_native(self) -> None:
        status, out, err = _build_and_launch("-O1")
        self.assertEqual(status, 0, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out, WANT_OUT, f"stdout={out!r}")
        self.assertEqual(err, "", f"stderr={err[-2000:]}")


if __name__ == "__main__":
    unittest.main()
