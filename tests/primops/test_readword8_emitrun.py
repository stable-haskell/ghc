# SPDX-License-Identifier: Apache-2.0
"""PRIMOP-FAM-READWORD8 emit-run: the readWord8OffAddr# emitter forwards the index.

Drives the Spec emitter (not ``Addr`` directly) against a native segment
with index != 0, closing the WC-1-style residual: the exec test cannot see
the index because the static profile refuses first, so an index->0 mutant
survives it. Values mirror the readword8-* MemCheck pins and the native
conformance twins. The probe (``fixtures/ReadWord8EmitRun.java``) is
compiled at test time against the built jars, mirroring the WHC-1
CompilerAbiCheck emit-and-run case (which this slice may not extend:
governor-owned file).

Kills ``fixtures/mutants/readword8-index-const0.patch`` (M3: the index
load becomes ``lconst_0``): the probe exits 1 with
``FAIL emitrun-ix-2: ix=2`` (plus base1-ix1 and zx-80/00/7f; zx-ff
passes since byte 0 is 0xFF). Replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun.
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
PROBE = FIXTURES / "ReadWord8EmitRun.java"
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


class ReadWord8EmitRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_emit_run_index_and_zero_extend(self) -> None:
        with tempfile.TemporaryDirectory(prefix="readword8-emitrun-") as td:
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
                 "ReadWord8EmitRun"],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout[-2000:])
            for needle in (
                "ok emitrun-ix-2",
                "ok emitrun-base1-ix1",
                "ok emitrun-base12-ix0",
                "ok emitrun-zx-ff",
                "ok emitrun-zx-80",
                "ok emitrun-zx-00",
                "ok emitrun-zx-7f",
                "emitrun-cases 7",
            ):
                self.assertIn(needle, run.stdout)


if __name__ == "__main__":
    unittest.main()
