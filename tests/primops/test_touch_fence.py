# SPDX-License-Identifier: Apache-2.0
"""TOUCH-TT-1 fence observation: the touch# helper is a real reachability fence.

Compiles ``fixtures/TouchFenceProbe.java`` against the real RTS jar and
executes the fence it routes through (``ghcjvm.rts.Thunk.touch``), once
under the default tiered JIT and once under ``-Xcomp``. The verdict
comes from observed liveness, never from bytecode or call shape:

- ``control`` (negative control): an object held only weakly must be
  observed cleared, proving the harness can observe death. If this
  fails the run is inconclusive, not a pass.
- ``fence``: the fenced strong root survives 20 explicit collections
  with the fence executed after every one.
- ``nulledge``: ``touch(null)`` is a silent no-op (the emitter never
  null-checks).
- ``carriers``: every carrier shape on the reference lane passes
  through undisturbed.

Failing-first: on base 0d5007cd the probe does not compile
(``cannot find symbol: Thunk.touch``), so every test here fails.

FACT (FAM-TOUCH-READW8 review probe, pinned Temurin 25.0.3): HotSpot
keeps bytecode-live locals alive in practice, so the old
``isLinkHolder`` edge also survives; no liveness timing on this JDK
can distinguish it from the fence. INFERENCE: this test pins the
fence behavior plus the helper wiring; the spec guarantee (JLS
12.6.1, reachability at least until the fence even past DCE of a
dead pure call) comes from routing through
``Reference.reachabilityFence``. The emitter-to-helper edge itself is
pinned by the s2b class-bytes golden.
"""

from __future__ import annotations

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


def _ensure_jars() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file():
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


if __name__ == "__main__":
    unittest.main()
