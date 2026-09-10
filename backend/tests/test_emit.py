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
    Refusal,
    compile_skeleton,
    emit_block,
    inspect_clinit,
)
from lowering.ir import App, Binding, Block, OpApply, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402
from naming.names import name_entity  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")


def _swap() -> Binding:
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us1"), SlotRef("us0"))),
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
    """Each verification arm has a plant only that arm can satisfy.

    PlantBadVerify: well-formed non-empty <clinit> → refused=clinit.
    PlantBadStack: underflow in an ordinary method → refused=verify-error.
    A fall-through Block: Emit.main library-verify, not Loader.check.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-emit-v-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = [
            HERE / "plant" / "PlantBadVerify.java",
            HERE / "plant" / "PlantBadStack.java",
        ]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in plants]],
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
        cls.bad_clinit = dest.read_bytes()
        dest_stack = cls.work / "badstack.class"
        r = subprocess.run(
            [JAVA, "-cp", str(cls.cp), "ghcjvm.plant.PlantBadStack", str(dest_stack)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.bad_stack = dest_stack.read_bytes()

    def test_planted_bad_verify_is_observed_failing(self) -> None:
        dest = self.work / "run-bad.class"
        dest.write_bytes(self.bad_clinit)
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
        self.assertIn("refused=clinit", r.stdout, r.stderr + r.stdout)
        self.assertNotIn("refused=verify-error", r.stdout)

    def test_planted_bad_stack_is_verify_error(self) -> None:
        """Loader.check cf.verify: underflow not in <clinit>."""
        dest = self.work / "run-stack.class"
        dest.write_bytes(self.bad_stack)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.BadStack",
                "--method", "run$s0",
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=verify-error", r.stdout)
        self.assertNotIn("refused=clinit", r.stdout)
        self.assertNotIn("loaded=", r.stdout)
        self.assertNotIn("invoked=", r.stdout)

    def test_emit_main_library_verify_refuses_fall_through(self) -> None:
        """Emit.main ClassFile.verify: APPLY then no return. Loader is not in this path."""
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0, 1),
            body=(OpApply("+#", (0, 1), (2,)),),
        )
        with self.assertRaises(Refusal) as ctx:
            emit_block(block, self.work / "fallthrough", self.cp)
        self.assertIn("library-verify", str(ctx.exception))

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
            "ClassNotFoundException" in r.stderr or "ClassNotFound" in r.stderr,
            r.stderr + r.stdout,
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
