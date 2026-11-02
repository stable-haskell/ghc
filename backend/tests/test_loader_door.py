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
        d033 = [HERE / "plant" / n for n in ("PlantEvilSuper.java", "PlantBadSuper.java")]
        d042 = [HERE / "plant" / n for n in ("PlantEvilDefault.java", "PlantIfaceImpl.java")]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *(str(p) for p in d033 + d042)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.bad_super = (
            cls.cp / "ghcjvm" / "plant" / "PlantBadSuper.class"
        ).read_bytes()
        cls.iface_impl = (
            cls.cp / "ghcjvm" / "plant" / "PlantIfaceImpl.class"
        ).read_bytes()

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


class SuperclassDoorTests(unittest.TestCase):
    """D-033: the backend loader refuses a non-Object superclass.

    The plant's superclass <clinit> prints a marker; the refusal must
    happen before defineClass so that marker never appears.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-door33-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = [HERE / "plant" / n for n in ("PlantEvilSuper.java", "PlantBadSuper.java")]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *(str(p) for p in plants)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.bad_super = (
            cls.cp / "ghcjvm" / "plant" / "PlantBadSuper.class"
        ).read_bytes()

    def _launch(self, dest: Path):
        return subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.PlantBadSuper",
                "--method", "run$s0",
            ],
            capture_output=True, text=True,
        )

    def test_non_object_superclass_is_refused_via_bytes(self) -> None:
        dest = self.work / "badsuper.class"
        dest.write_bytes(self.bad_super)
        r = self._launch(dest)
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=superclass", r.stdout)
        self.assertNotIn("evil-super-clinit", r.stdout)
        self.assertNotIn("invoked=", r.stdout)

    def test_non_object_superclass_is_refused_from_classpath(self) -> None:
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--name", "ghcjvm.plant.PlantBadSuper",
                "--method", "run$s0",
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=superclass", r.stdout)
        self.assertNotIn("evil-super-clinit", r.stdout)
        self.assertNotIn("loaded=", r.stdout)


class SuperinterfaceDoorTests(unittest.TestCase):
    """D-042: the backend loader refuses any implemented interface.

    The plant's interface <clinit> prints a marker via its field
    initializer; the refusal must happen before defineClass so that
    marker never appears. A normal emitted class (Object superclass,
    no interfaces) still passes, pinning that the new checks do not
    reject good output.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-door42-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = [HERE / "plant" / n for n in ("PlantEvilDefault.java", "PlantIfaceImpl.java")]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *(str(p) for p in plants)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.iface_impl = (
            cls.cp / "ghcjvm" / "plant" / "PlantIfaceImpl.class"
        ).read_bytes()

    def test_interface_with_default_and_clinit_is_refused_via_bytes(self) -> None:
        dest = self.work / "ifaceimpl.class"
        dest.write_bytes(self.iface_impl)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.PlantIfaceImpl",
                "--method", "run$s0",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=interfaces", r.stdout)
        self.assertNotIn("evil-iface-clinit", r.stdout)
        self.assertNotIn("invoked=", r.stdout)

    def test_emitted_class_still_passes_the_new_checks(self) -> None:
        """Control: Object superclass plus no interfaces still loads."""
        data, binary, member = emit_block(lower(_add(), FROZEN), self.work / "add42")
        dest = self.work / "add42.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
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
