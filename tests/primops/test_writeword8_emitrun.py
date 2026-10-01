# SPDX-License-Identifier: Apache-2.0
"""WRITEWORD8 emit-run: the writeWord8OffAddr# emitter forwards offset and value.

Drives the Spec emitter (not ``Addr`` directly) against a writable native
segment, closing WW8-1: the exec test cannot see the offset or the value
because the static profile refuses first, so an offset->0 mutant and an
offset/value-swap mutant survive it. Values mirror the writeword8-*
MemCheck pins and the native conformance twins. The probe
(``fixtures/WriteWord8EmitRun.java``) is compiled at test time against
the built jars, mirroring the READWORD8 ``test_readword8_emitrun.py``
probe (which this slice does not extend: sibling-slice file).

Kills ``fixtures/mutants/writeword8-offset-const0.patch`` (WW8-1a: the
offset load becomes ``lconst_0``): ``FAIL emitrun-off3-val05:
byte[0]=5 want 0`` and three further FAILs, exit 1. Kills
``fixtures/mutants/writeword8-offset-value-swap.patch`` (WW8-1b: the
offset and value lane loads trade places): ``FAIL emitrun-off3-val05:
byte[3]=0 want 5`` then ``IndexOutOfBoundsException`` on the 0x41 lane
as offset 65, exit 1. Replay with ``patch -p1`` in a scratch export,
rebuild the jars, rerun.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = Path(__file__).resolve().parent / "fixtures"
PROBE = FIXTURES / "WriteWord8EmitRun.java"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"


def _bindir() -> Path | None:
    home = os.environ.get("JAVA_HOME")
    return Path(home) / "bin" if home else None


def _java() -> str:
    d = _bindir()
    return str(d / "java") if d else "java"


def _javac() -> str:
    d = _bindir()
    if d is not None:
        return str(d / "javac")
    found = shutil.which("javac")
    if found is None:
        raise AssertionError("javac not found (no JAVA_HOME, none on PATH)")
    return found


def _jar_inputs_digest() -> str | None:
    """sha256 over the sorted jar-input paths and contents (B5A-3).

    Covers exactly the derivation inputs of the two jars (``jvm/rts/src``
    and ``jvm/compiler/src``). Returns None on any read error so the
    caller fails closed to a rebuild.
    """
    try:
        digest = hashlib.sha256()
        for root in ("jvm/rts/src", "jvm/compiler/src"):
            src_root = ROOT / root
            if not src_root.is_dir():
                return None
            entries = sorted(
                (path.relative_to(ROOT).as_posix(), path)
                for path in src_root.rglob("*")
                if not path.is_dir()
            )
            for rel, path in entries:
                digest.update(rel.encode("utf-8"))
                digest.update(b"\0")
                digest.update(path.read_bytes())
                digest.update(b"\0")
    except OSError:
        return None
    return digest.hexdigest()


def _jars_fresh() -> bool:
    """True only if both jars exist and match the recorded input digest.

    Existence alone is not enough: a source edit (or mutant) made after
    the jar build must force a rebuild, otherwise tests pass on stale
    bytecode (B5A-3). Fail-closed: missing jars, a missing/corrupt
    stamp, a digest mismatch, or any read error reports stale.
    """
    if not (RTS_JAR.is_file() and COMPILER_JAR.is_file()):
        return False
    try:
        recorded = (
            (ROOT / ".build" / "jvm" / ".jar-inputs.sha256").read_text(encoding="utf-8").split()
        )
    except OSError:
        return False
    if not recorded:
        return False
    current = _jar_inputs_digest()
    return current is not None and recorded[0] == current


def _ensure_jars() -> None:
    if _jars_fresh():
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
    digest = _jar_inputs_digest()
    if digest is None:
        return
    stamp = ROOT / ".build" / "jvm" / ".jar-inputs.sha256"
    stamp.parent.mkdir(parents=True, exist_ok=True)
    tmp = stamp.with_name(".jar-inputs.sha256.tmp")
    tmp.write_text(digest + "\n", encoding="utf-8")
    os.replace(tmp, stamp)


class WriteWord8EmitRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_emit_run_offset_value_and_truncation(self) -> None:
        with tempfile.TemporaryDirectory(prefix="writeword8-emitrun-") as td:
            cp = os.pathsep.join((str(COMPILER_JAR), str(RTS_JAR)))
            build = subprocess.run(
                [_javac(), "-cp", cp, "-d", td, str(PROBE)],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                [_java(), "-Xmx1g", "-cp",
                 os.pathsep.join((td, str(COMPILER_JAR), str(RTS_JAR))),
                 "WriteWord8EmitRun"],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout[-2000:])
            for needle in (
                "ok emitrun-off3-val05",
                "ok emitrun-off-0",
                "ok emitrun-off-15",
                "ok emitrun-base8-ix0",
                "ok emitrun-val-80",
                "ok emitrun-wide-1ab",
                "emitrun-cases 6",
            ):
                self.assertIn(needle, run.stdout)


if __name__ == "__main__":
    unittest.main()
