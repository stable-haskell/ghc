#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC8: classloader unload/soak. N generations, then GC.

N=20 loads through a fresh Loader each time. 0 remaining loaders bound
a COUNT of 20 loader generations with 0 remaining. Successive generations
share a heap and a GC schedule in one JVM, so they are not independent
draws and no leak RATE is claimed -- and never "no leak" unqualified
(GOAL-0004-FREEZE.md §3).

Control: a planted method that stashes the loader in a parent-loader
static list. After GC those loaders are still alive. The restored path
is an emitted ``+#`` that stores nothing.

Uncovered (GOAL-0004-FREEZE.md §2):

* ``System.gc`` is a hint. The soak loops with allocation pressure;
  it does not claim a particular collector.
* Parent-loader classes (Bank, Launch, Keep) are not under test.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
ADV = BACKEND / "adversarial"
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton, emit_block  # noqa: E402
from lowering.ir import App, Binding, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")
N = 20
OBSERVED = "0 of 20 generations remained"  # a count; see the docstring


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= in {stdout!r}")


class SoakTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ac8-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = sorted(ADV.glob("*.java"))
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in plants]],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.leak_bytes = (
            cls.cp / "ghcjvm" / "adversarial" / "PlantLeak.class"
        ).read_bytes()
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        data, binary, member = emit_block(block, cls.work / "add", cls.cp)
        cls.clean_bytes = data
        cls.clean_binary = binary
        cls.clean_member = member

    def _soak(self, data: bytes, binary: str, member: str, extra: list[str]):
        dest = self.work / "soak.class"
        dest.write_bytes(data)
        cmd = [
            JAVA, "-Xmx256m", "-cp", str(self.cp),
            "ghcjvm.adversarial.Soak",
            str(N), str(dest), binary, member, *extra,
        ]
        r = subprocess.run(cmd, capture_output=True, text=True)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        return r

    def test_planted_static_registry_keeps_loaders_alive(self) -> None:
        """Control. A soak that cannot see a leak is not an instrument."""
        r = self._soak(
            self.leak_bytes,
            "ghcjvm.adversarial.PlantLeak",
            "run$s0",
            ["leak"],
        )
        self.assertEqual(_field(r.stdout, "n"), str(N))
        self.assertEqual(_field(r.stdout, "leak"), "1")
        self.assertEqual(_field(r.stdout, "alive-loaders"), str(N), r.stdout)
        self.assertEqual(_field(r.stdout, "held"), str(N), r.stdout)

    def test_the_clean_arm_actually_executes_the_emitted_code(self) -> None:
        """Witness that the clean arm RUNS the class, not just defines it.

        The clean arm used to define N classes and never invoke one, so it
        measured reclamation after definition -- weaker than the property
        AC8 claims. Moving the invoke was not sufficient on its own: with
        an all-zero Bank the result is 0, and a skipped call is
        indistinguishable from a call returning 0.

        So the soak now runs the emitted ``+#`` over non-zero inputs
        (7 and 5) and accumulates the results. N generations must report
        ``invoked=N`` and ``witness=N*12``. Deleting the invocation makes
        both wrong, which is the mutation this test rejects.

        Does NOT cover: whether the JIT compiled the method, or execution
        of any form other than the corpus ``+#``.
        """
        r = self._soak(
            self.clean_bytes, self.clean_binary, self.clean_member, [],
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "n"), str(N), r.stdout)
        self.assertEqual(
            _field(r.stdout, "invoked"), str(N),
            f"clean arm did not execute all {N} generations: {r.stdout}",
        )
        self.assertEqual(
            _field(r.stdout, "witness"), str(N * 12),
            f"clean arm executed but produced the wrong value: {r.stdout}",
        )

    def test_n_emitted_loaders_are_reclaimed(self) -> None:
        """0 remaining of 20 generations -- a count in one JVM, not a rate."""
        r = self._soak(
            self.clean_bytes, self.clean_binary, self.clean_member, [],
        )
        self.assertEqual(_field(r.stdout, "n"), str(N))
        self.assertEqual(_field(r.stdout, "leak"), "0")
        alive = int(_field(r.stdout, "alive-loaders"))
        self.assertEqual(
            alive,
            0,
            f"{alive} loaders remained after {N} generations ({OBSERVED}); "
            + r.stdout,
        )
        self.assertEqual(int(_field(r.stdout, "alive-classes")), 0, r.stdout)


if __name__ == "__main__":
    unittest.main()
