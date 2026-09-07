#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""plan._terminates and Emit.terminates must agree. A comment is not an instrument.

Shapes come from lowering.ir.Op, not from a list copied out of this
file. A new Op constructor without a fixture fails
test_ir_op_union_is_exactly_the_fixture_set.

N=18 cases, enumerated by construction rather than sampled: coverage, not a
rate -- the rule of three needs independent draws. They never prove the two
implementations identical on every tree. Does NOT cover:

* join-body termination (both functions are asked about a method body);
* encodings Emit.parseAll refuses;
* MAX_EXPR_DEPTH nested case;
* simultaneous opposite mutations that cancel.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from typing import get_args

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton, encode_block  # noqa: E402
from lowering.ir import (  # noqa: E402
    Block,
    Op,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
)
from naming.names import name_entity  # noqa: E402
from split.plan import _terminates  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")

_RET = OpReturn((0,))
_ADD = OpApply("+#", (0, 1), (1,))
_TERM_CASE = OpCase(
    0,
    (("0#", (_RET,)), ("__DEFAULT", (_RET,))),
)
_FT_CASE = OpCase(
    0,
    (("0#", (_ADD,)), ("__DEFAULT", (_ADD,))),
)


def _shapes() -> list[tuple[str, tuple]]:
    inner_term = _TERM_CASE
    mid_term = OpCase(0, (("0#", (inner_term,)), ("__DEFAULT", (_RET,))))
    nest3_term = OpCase(0, (("0#", (mid_term,)), ("__DEFAULT", (_RET,))))
    inner_ft = _FT_CASE
    mid_ft = OpCase(0, (("0#", (inner_ft,)), ("__DEFAULT", (_ADD,))))
    nest3_ft = OpCase(0, (("0#", (mid_ft,)), ("__DEFAULT", (_ADD,))))
    high_a = OpCase(
        1,
        (
            ("0#", (_ADD, inner_ft)),
            ("__DEFAULT", (_ADD,)),
        ),
    )
    high_a_term = OpCase(
        1,
        (
            ("0#", (_ADD, inner_term)),
            ("__DEFAULT", (_RET,)),
        ),
    )
    return [
        ("empty", ()),
        ("APPLY last", (_ADD,)),
        ("UNBOX last", (OpUnbox("I#", 0, 1),)),
        ("LIT last", (OpLit("1#", 0),)),
        ("JUMP last", (OpJump("k", (0,)),)),
        ("RETURN last", (_RET,)),
        ("RETURN non-final", (_RET, _ADD)),
        ("RETURN after APPLY", (_ADD, _RET)),
        ("JUMP non-final", (OpJump("k", (0,)), _ADD)),
        ("JUMP after APPLY", (_ADD, OpJump("k", (0,)))),
        ("CASE all-terminate", (_TERM_CASE,)),
        ("CASE one-fallthrough", (_FT_CASE,)),
        ("CASE zero-alts", (OpCase(0, ()),)),
        ("CASE nested-3 terminate", (nest3_term,)),
        ("CASE nested-3 fallthrough", (nest3_ft,)),
        ("CASE last-alt-op-is-CASE fallthrough", (high_a,)),
        ("CASE last-alt-op-is-CASE terminate", (high_a_term,)),
        ("CASE JUMP-alt", (OpCase(0, (("0#", (OpJump("k", (0,)),)), ("__DEFAULT", (_RET,)))),)),
    ]


def _walk(ops: tuple) -> list:
    out: list = []
    for op in ops:
        out.append(op)
        if isinstance(op, OpCase):
            for _tag, body in op.alts:
                out.extend(_walk(body))
    return out


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class TerminatesAgreeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-term-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantTerminates.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)

    def _java_terminates(self, ops: tuple) -> bool:
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0, 1),
            body=ops,
        )
        txt = self.work / "block.txt"
        txt.write_text(encode_block(block), encoding="utf-8")
        r = subprocess.run(
            [JAVA, "-cp", str(self.cp), "ghcjvm.plant.PlantTerminates", str(txt)],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        v = _field(r.stdout, "terminates")
        self.assertIn(v, ("True", "False", "true", "false"), r.stdout)
        return v.lower() == "true"

    def test_ir_op_union_is_exactly_the_fixture_set(self) -> None:
        seen: set[type] = set()
        for _label, ops in _shapes():
            for op in _walk(ops):
                seen.add(type(op))
        self.assertEqual(set(get_args(Op)), seen, seen)

    def test_plan_and_emit_terminates_agree(self) -> None:
        shapes = _shapes()
        n = len(shapes)
        self.assertGreaterEqual(n, 16, n)
        for label, ops in shapes:
            with self.subTest(label=label):
                py = _terminates(ops)
                java = self._java_terminates(ops)
                self.assertEqual(
                    py,
                    java,
                    f"{label}: plan._terminates={py} Emit.terminates={java}",
                )


if __name__ == "__main__":
    unittest.main()
