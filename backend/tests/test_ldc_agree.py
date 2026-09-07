#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""plan._needs_ldc_int and Emit.loadInt's ldc arm must agree.

Bounds come from Emit.loadInt (iconst -1..5, bipush byte, sipush
short, else ldc) and from plan._needs_ldc_int (signed short). A new
boundary without a fixture is a blind spot.

N=13 cases, enumerated by construction rather than sampled, so this is
coverage and not a rate -- the rule of three needs independent draws. Does NOT cover:

* iconst vs bipush vs sipush among the non-ldc values (the pool
  decision is only ldc vs not);
* slot indices outside Java int / parseInt;
* ldc of Long/Double from OpLit text, only CONSTANT_Integer from
  loadInt.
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
from lowering.ir import Block, OpLit, OpReturn  # noqa: E402
from naming.names import name_entity  # noqa: E402
from split.plan import _needs_ldc_int  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")


def _values() -> list[int]:
    """Boundaries of loadInt: iconst, byte, short, then ldc."""
    return [
        -32769,
        -32768,
        -129,
        -128,
        -1,
        0,
        5,
        6,
        127,
        128,
        32767,
        32768,
        32769,
    ]


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class LdcAgreeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ldc-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantHasLdc.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)

    def _java_ldc(self, dest: int) -> bool:
        named = name_entity("C1Prim.addPrim", FROZEN)
        ret_slot = dest if dest >= 0 else 0
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0, 1),
            body=(OpLit("0#", dest), OpReturn((ret_slot,))),
        )
        data, _b, _m = emit_block(block, self.work / f"d{dest}", self.cp)
        destp = self.work / f"d{dest}.class"
        destp.write_bytes(data)
        r = subprocess.run(
            [JAVA, "-cp", str(self.cp), "ghcjvm.plant.PlantHasLdc",
             str(destp), str(dest)],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        v = _field(r.stdout, "ldc-int")
        self.assertIn(v, ("true", "false"), r.stdout)
        return v == "true"

    def test_plan_and_emit_ldc_agree(self) -> None:
        vals = _values()
        n = len(vals)
        self.assertEqual(n, 13, n)
        for dest in vals:
            with self.subTest(dest=dest):
                py = _needs_ldc_int(dest)
                java = self._java_ldc(dest)
                self.assertEqual(
                    py,
                    java,
                    f"dest={dest}: plan._needs_ldc_int={py} "
                    f"Emit.loadInt ldc={java}",
                )


if __name__ == "__main__":
    unittest.main()
