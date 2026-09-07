#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""HIGH-6: generated classes enter the JVM only through Loader.check.

Two holes review 1030 confirmed:

1. Launch without --bytes used Class.forName on the app loader, so
   Loader.check never ran.
2. <clinit> was inspected only by Emit --inspect (test-only), not by
   Loader.define. A javac class with static { CAF = 41+1; } ran and
   printed clinit-ran=1 CAF=42.

The planted class must be REFUSED on every Launch path. An emitted
class on -cp must still load, but only after check.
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
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton, emit_block  # noqa: E402
from lowering.ir import App, Binding, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")


def _add() -> Binding:
    return Binding(
        identity="C1Prim.addPrim",
        slots=("a", "b"),
        body=App("+#", (SlotRef("a"), SlotRef("b"))),
    )


class ClinitDoorTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-door-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantClinitCaf.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp), str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.planted = cls.cp / "ghcjvm" / "plant" / "PlantClinitCaf.class"
        cls.plant_bytes = cls.planted.read_bytes()

    def test_planted_caf_clinit_is_refused_via_bytes(self) -> None:
        dest = self.work / "caf.class"
        dest.write_bytes(self.plant_bytes)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.PlantClinitCaf",
                "--method", "run$s0",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=clinit", r.stdout)
        self.assertNotIn("clinit-ran=1", r.stdout)
        self.assertNotIn("CAF=42", r.stdout)
        self.assertNotIn("invoked=", r.stdout)

    def test_planted_caf_clinit_is_refused_from_classpath(self) -> None:
        """The Class.forName hole: no --bytes, class lives on -cp."""
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--name", "ghcjvm.plant.PlantClinitCaf",
                "--method", "run$s0",
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=clinit", r.stdout)
        self.assertNotIn("clinit-ran=1", r.stdout)
        self.assertNotIn("CAF=42", r.stdout)
        self.assertNotIn("loaded=", r.stdout)

    def test_emitted_class_on_classpath_still_loads_through_loader(self) -> None:
        data, binary, member = emit_block(lower(_add(), FROZEN), self.work / "add")
        dest = self.cp.joinpath(*binary.split(".")).with_suffix(".class")
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--name", binary,
                "--method", member,
                "--set-long", "0=1",
                "--set-long", "1=2",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("invoked=" + member, r.stdout)
        self.assertRegex(r.stdout, r"(?m)^values=3$")
        self.assertNotIn("refused=", r.stdout)


if __name__ == "__main__":
    unittest.main()
