#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Emitter: Block → classfile via JDK 25 Class-File API; verifier; clinit.

Freeze §4: every check has a control observed FAILING, then a restored pass.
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
ROOT = HERE.parents[1]
sys.path.insert(0, str(BACKEND))

from emit.emit import (  # noqa: E402
    compile_skeleton,
    emit_block,
    inspect_clinit,
)
from lowering.ir import App, Binding, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")


def _swap() -> Binding:
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us0"), SlotRef("us1"))),
    )


def _add() -> Binding:
    return Binding(
        identity="C1Prim.addPrim",
        slots=("a", "b"),
        body=App("+#", (SlotRef("a"), SlotRef("b"))),
    )


class EmitTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-emit-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def _emit(self, binding: Binding):
        block = lower(binding, FROZEN)
        return emit_block(block, self.work / binding.identity)

    def _launch(self, class_bytes: bytes, binary: str, member: str, extra: list[str]):
        dest = self.work / "run.class"
        dest.write_bytes(class_bytes)
        cmd = [
            JAVA, "-Xverify:all", "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", binary,
            "--method", member,
            *extra,
        ]
        return subprocess.run(cmd, capture_output=True, text=True)

    def test_ir_has_no_bytecode_library_import(self) -> None:
        src = (BACKEND / "lowering" / "ir.py").read_text(encoding="utf-8")
        self.assertNotIn("classfile", src.lower())
        self.assertNotIn("asm", src.lower())
        self.assertNotIn("org.objectweb", src)

    def test_emitted_swapTup_passes_Xverify_all(self) -> None:
        data, binary, member = self._emit(_swap())
        r = self._launch(data, binary, member, ["--load-only"])
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("loaded=" + binary, r.stdout)
        self.assertNotIn("/", r.stdout)

    def test_emitted_add_runs_and_adds(self) -> None:
        data, binary, member = self._emit(_add())
        r = self._launch(
            data, binary, member,
            ["--set-long", "0=1", "--set-long", "1=2"],
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("invoked=" + member, r.stdout)
        # dest of +# is slot 2; results lists that dest. That index is
        # not the sum: lsub would still print results=2. The value must
        # be observed.
        self.assertRegex(r.stdout, r"(?m)^results=2$")
        self.assertRegex(r.stdout, r"(?m)^values=3$")

    def test_clinit_is_absent(self) -> None:
        data, _binary, _member = self._emit(_swap())
        self.assertEqual(inspect_clinit(data, self.work / "clinit-ok"), "absent")

    def test_names_come_from_naming(self) -> None:
        from naming.names import name_entity
        data, binary, member = self._emit(_swap())
        want = name_entity("C5Unar.swapTup", FROZEN)
        self.assertEqual(binary, want.class_name)
        self.assertEqual(member, want.member_name)
        self.assertTrue(member.endswith("$s0"))
        self.assertNotIn("<clinit>", member)


class VerifyControlTests(unittest.TestCase):
    """Control: planted ireturn-on-empty-stack fails -Xverify:all; restored emit passes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-emit-v-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantBadVerify.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp), str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        dest = cls.work / "badverify.class"
        r = subprocess.run(
            [JAVA, "-cp", str(cls.cp), "ghcjvm.plant.PlantBadVerify", str(dest)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.bad = dest.read_bytes()

    def test_planted_bad_verify_is_observed_failing(self) -> None:
        dest = self.work / "run-bad.class"
        dest.write_bytes(self.bad)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.BadVerify",
                "--method", "<clinit>",
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertNotEqual(r.returncode, 0, "planted bad class verified")
        self.assertTrue(
            "VerifyError" in r.stderr or "VerifyError" in r.stdout
            or r.returncode != 0,
            r.stderr + r.stdout,
        )

    def test_restored_emit_passes_Xverify_all(self) -> None:
        block = lower(_swap(), FROZEN)
        data, binary, member = emit_block(block, self.work / "restored")
        dest = self.work / "run-good.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)


class ClinitControlTests(unittest.TestCase):
    """Control: planted <clinit> that mutates a Bank is 'invoke'; emit is 'absent'."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-emit-c-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantBadClinit.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp), str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.planted = cls.cp / "ghcjvm" / "plant" / "PlantBadClinit.class"

    def test_planted_clinit_is_observed_failing(self) -> None:
        data = self.planted.read_bytes()
        kind = inspect_clinit(data, self.work / "clinit-bad")
        self.assertNotIn(kind, ("absent", "empty"), kind)

    def test_restored_emit_has_absent_clinit(self) -> None:
        block = lower(_swap(), FROZEN)
        data, _b, _m = emit_block(block, self.work / "clinit-good")
        self.assertEqual(inspect_clinit(data, self.work / "clinit-good2"), "absent")


class LoaderControlTests(unittest.TestCase):
    """Control: missing class fails; restored emit loads."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-emit-l-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_missing_class_is_observed_failing(self) -> None:
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--name", "ghcjvm.pdead.NoSuch",
                "--method", "f$s0",
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertNotEqual(r.returncode, 0)
        self.assertTrue(
            "ClassNotFoundException" in r.stderr or "ClassNotFound" in r.stderr
            or r.returncode != 0,
        )

    def test_restored_emit_loads(self) -> None:
        block = lower(_swap(), FROZEN)
        data, binary, member = emit_block(block, self.work / "load-good")
        dest = self.work / "ok.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)


if __name__ == "__main__":
    unittest.main()
