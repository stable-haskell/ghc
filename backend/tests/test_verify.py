#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verification is a loader precondition. Execution is impossible without it.

Freeze §4: plant an unverifiable class, run it through the loader, observe
REFUSAL (not execution), then restore a verified emit.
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
from naming.names import name_entity, parse_qualified  # noqa: E402
from verify.verify import identity_of  # noqa: E402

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


class IdentityDiagnosticTests(unittest.TestCase):
    def test_identity_of_uses_parse_qualified(self) -> None:
        named = name_entity("C5Unar.swapTup", FROZEN)
        self.assertEqual(
            identity_of(named.class_name, named.member_name),
            parse_qualified(named.qualified).identity,
        )
        self.assertEqual(identity_of(named.class_name, named.member_name), "C5Unar.swapTup")

    def test_a_non_generated_name_is_not_invented(self) -> None:
        self.assertEqual(identity_of("ghcjvm.plant.BadVerify", "bad"), "")


class LoaderPreconditionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-verify-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantNoStackMap.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp), str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        named = name_entity("C5Unar.swapTup", FROZEN)
        cls.binary = named.class_name
        cls.member = named.member_name
        cls.identity = named.identity
        dest = cls.work / "nostackmap.class"
        r = subprocess.run(
            [
                JAVA, "-cp", str(cls.cp), "ghcjvm.plant.PlantNoStackMap",
                str(dest), cls.binary, cls.member,
            ],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr or r.stdout)
        cls.planted = dest

    def test_planted_unverified_class_is_refused_not_executed(self) -> None:
        """THE control: loader consults verification; the method does not run."""
        r = subprocess.run(
            [
                JAVA, "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(self.planted),
                "--name", self.binary,
                "--method", self.member,
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 2, r.stderr + r.stdout)
        self.assertIn("refused=stack-map-missing", r.stdout)
        self.assertIn("identity=" + self.identity, r.stdout)
        self.assertNotIn("executed=1", r.stdout)
        self.assertNotIn("invoked=", r.stdout)
        self.assertNotIn("loaded=", r.stdout)

    def test_restored_verified_emit_executes(self) -> None:
        block = lower(_swap(), FROZEN)
        data, binary, member = emit_block(block, self.work / "good")
        dest = self.work / "good.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("loaded=" + binary, r.stdout)
        self.assertNotIn("refused=", r.stdout)
        self.assertEqual(identity_of(binary, member), "C5Unar.swapTup")

    def test_loader_java_identity_matches_parse_qualified(self) -> None:
        """The Java inverse used in the refusal line is bound to naming."""
        r = subprocess.run(
            [
                JAVA, "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(self.planted),
                "--name", self.binary,
                "--method", self.member,
            ],
            capture_output=True, text=True,
        )
        ident = identity_of(self.binary, self.member)
        self.assertEqual(ident, parse_qualified(self.binary + "." + self.member).identity)
        self.assertIn("identity=" + ident, r.stdout)


if __name__ == "__main__":
    unittest.main()
