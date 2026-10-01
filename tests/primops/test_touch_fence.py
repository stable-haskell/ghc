# SPDX-License-Identifier: Apache-2.0
"""TOUCH-TT-1 fence wiring plus the TT-2b fence-mechanism pin.

Compiles ``fixtures/TouchFenceProbe.java`` against the real RTS jar and
executes the helper it routes through (``ghcjvm.rts.Thunk.touch``),
once under the default tiered JIT and once under ``-Xcomp``:

- ``control`` (negative control): an object held only weakly must be
  observed cleared, proving the harness can observe death. If this
  fails the run is inconclusive, not a pass.
- ``fence``: the fenced strong root survives 20 explicit collections
  with the helper executed after every one. This pins the helper
  wiring plus JIT-observed liveness, NOT the fence mechanism (TT1-1).
- ``nulledge``: ``touch(null)`` is a silent no-op (the emitter never
  null-checks).
- ``carriers``: every carrier shape on the reference lane passes
  through undisturbed.

TT1-1 honesty note: no probe mode here can observe the fence itself.
The ``witness.get() != pinned`` comparison after each collection roots
``pinned`` whatever ``touch`` does, so the empty-helper mutant passes
every liveness mode. The fence mechanism is pinned structurally
instead: ``test_helper_calls_reachability_fence`` asserts via
``javap -c`` that ``Thunk.touch`` calls
``Reference.reachabilityFence``, and the JLS 12.6.1 spec guarantee
(reachability at least until the fence, even past DCE of a dead pure
call) does the rest. The single-hunk mutant
``fixtures/mutants/touch-empty-helper.patch`` (fence body removed) is
killed only by that check. Replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun. The mutant lives beside this test,
not under ``conformance/mutants/``: no value printed by a conformance
twin can observe liveness (TOUCH-TT-2 precedent).

Failing-first: on base 0d5007cd the probe does not compile
(``cannot find symbol: Thunk.touch``), so every test here fails.

FACT (FAM-TOUCH-READW8 review probe, pinned Temurin 25.0.3): HotSpot
keeps bytecode-live locals alive in practice, so the old
``isLinkHolder`` edge also survives; no liveness timing on this JDK
can distinguish it from the fence. INFERENCE: the liveness modes pin
the helper wiring plus observed behavior; the fence itself is pinned
by the javap check plus the ``reachabilityFence`` spec guarantee. The
emitter-to-helper edge is pinned by the s2b class-bytes golden and
the keepalive tests.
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
PROBE = FIXTURES / "TouchFenceProbe.java"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"


def _tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / name) if home else name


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


def _compile_probe(work: Path) -> Path:
    out = work / "classes"
    out.mkdir()
    proc = subprocess.run(
        [_tool("javac"), "--release", "25", "-cp", str(RTS_JAR),
         "-d", str(out), str(PROBE)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "TouchFenceProbe javac failed (helper absent?):\n"
            + proc.stderr[-2000:]
        )
    return out


def _run_probe(classes: Path, mode: str, jvm_opts: list[str]) -> str:
    proc = subprocess.run(
        [_tool("java"), *jvm_opts, "-cp",
         os.pathsep.join((str(classes), str(RTS_JAR))),
         "TouchFenceProbe", mode],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"probe {mode} {jvm_opts or ['default']} exit {proc.returncode}:\n"
            f"stdout={proc.stdout[-1000:]}\nstderr={proc.stderr[-1000:]}"
        )
    return proc.stdout


def _thunk_disassembly() -> str:
    proc = subprocess.run(
        [_tool("javap"), "-c", "-p", "-cp", str(RTS_JAR),
         "ghcjvm.rts.Thunk"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"javap -c ghcjvm.rts.Thunk exit {proc.returncode}:\n"
            f"{proc.stderr[-2000:]}"
        )
    return proc.stdout


def _touch_method_block(dis: str) -> str:
    """javap block of ``Thunk.touch(Object)`` (up to the blank line)."""
    lines = dis.splitlines()
    start = next(
        (i for i, line in enumerate(lines) if "static void touch(" in line),
        None,
    )
    if start is None:
        raise AssertionError(
            "Thunk.touch absent from javap output; helper lost?\n"
            + dis[:2000]
        )
    end = next(
        (i for i in range(start + 1, len(lines)) if lines[i].strip() == ""),
        len(lines),
    )
    return "\n".join(lines[start:end])


class TouchFence(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()
        cls.work = Path(tempfile.mkdtemp(prefix="touch-fence-"))
        cls.classes = _compile_probe(cls.work)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.work, ignore_errors=True)

    def test_control_observes_death(self) -> None:
        out = _run_probe(self.classes, "control", [])
        self.assertIn("CONTROL-CLEARED:", out)

    def test_fence_holds_default_jit(self) -> None:
        out = _run_probe(self.classes, "fence", [])
        self.assertIn("FENCE-HELD:20", out)

    def test_fence_holds_xcomp(self) -> None:
        out = _run_probe(self.classes, "fence", ["-Xcomp"])
        self.assertIn("FENCE-HELD:20", out)

    def test_null_edge_silent(self) -> None:
        out = _run_probe(self.classes, "nulledge", [])
        self.assertIn("NULL-OK", out)

    def test_carriers_undisturbed(self) -> None:
        out = _run_probe(self.classes, "carriers", [])
        self.assertIn("CARRIERS-OK", out)

    def test_helper_calls_reachability_fence(self) -> None:
        block = _touch_method_block(_thunk_disassembly())
        self.assertIn(
            "java/lang/ref/Reference.reachabilityFence",
            block,
            f"Thunk.touch no longer calls the reachability fence:\n{block}",
        )


if __name__ == "__main__":
    unittest.main()
