#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Execution tests: Launch must observe VALUES, not only result indices.

HIGH-5: ``test_emitted_add_runs_and_adds`` used to assert ``results=2``
(the dest slot). ``ladd`` as ``lsub`` still printed ``results=2``.
These tests assert the bank contents.

Covers every R4.1 admitted form, Unbox I#/D#, unboxed literals, and the
unboxed-sum Case that lowering tested without emitting (HIGH-1).

Freeze §4: every check has a control observed FAILING, then a restored
pass. The dest-alias plant is here because ``_Slots.alloc`` lives in
``backend/lowering/`` (DENY for this repair).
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
from lowering.ir import (  # noqa: E402
    App,
    Binding,
    Block,
    Case,
    JoinBinder,
    Jump,
    Lit,
    OpApply,
    OpReturn,
    Ret,
    SlotRef,
    Unbox,
)
from lowering.lower import lower  # noqa: E402
from naming.names import name_entity  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class ExecuteTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-exec-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def _emit(self, binding: Binding):
        block = lower(binding, FROZEN)
        return emit_block(block, self.work / binding.identity)

    def _launch(self, class_bytes: bytes, binary: str, member: str, extra: list[str]):
        dest = self.work / (binary.replace(".", "_") + ".class")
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

    def _run(self, binding: Binding, extra: list[str]):
        data, binary, member = self._emit(binding)
        r = self._launch(data, binary, member, extra)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("invoked=" + member, r.stdout)
        return r

    def test_add_int_observes_the_sum_not_the_dest_index(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            ["--set-long", "0=1", "--set-long", "1=2"],
        )
        self.assertEqual(_field(r.stdout, "results"), "2")
        self.assertEqual(_field(r.stdout, "values"), "3")

    def test_add_int_negative_operand(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            ["--set-long", "0=1", "--set-long", "1=-4"],
        )
        self.assertEqual(_field(r.stdout, "values"), "-3")

    def test_add_double(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.addDouble",
                slots=("a", "b"),
                body=App("+##", (SlotRef("a"), SlotRef("b"))),
            ),
            ["--set-double", "0=1.5", "--set-double", "1=2.5"],
        )
        self.assertEqual(_field(r.stdout, "dvalues"), "4.0")

    def test_box_I_hash(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.mkI",
                slots=("n",),
                body=App("I#", (SlotRef("n"),)),
            ),
            ["--set-long", "0=42"],
        )
        self.assertEqual(_field(r.stdout, "ovalues"), "I:42")

    def test_box_D_hash(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.mkD",
                slots=("n",),
                body=App("D#", (SlotRef("n"),)),
            ),
            ["--set-double", "0=1.5"],
        )
        self.assertEqual(_field(r.stdout, "ovalues"), "D:1.5")

    def test_unboxed_pair_keeps_distinct_components(self) -> None:
        """(#,#) of (10, 20) swapped is 20,10. Dest aliasing yields 10,10."""
        r = self._run(
            Binding(
                identity="C5Unar.swapTup",
                source_arity=1,
                slots=("us0", "us1"),
                body=App("(#,#)", (SlotRef("us1"), SlotRef("us0"))),
            ),
            ["--set-long", "0=10", "--set-long", "1=20"],
        )
        self.assertEqual(_field(r.stdout, "values"), "20,10")

    def test_int2Double(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.int2Double",
                slots=("n",),
                body=App("int2Double#", (SlotRef("n"),)),
            ),
            ["--set-long", "0=5"],
        )
        self.assertEqual(_field(r.stdout, "dvalues"), "5.0")

    def test_word2Int(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.word2Int",
                slots=("n",),
                body=App("word2Int#", (SlotRef("n"),)),
            ),
            ["--set-long", "0=7"],
        )
        self.assertEqual(_field(r.stdout, "values"), "7")

    def test_addPrim_strict_seq_from_corpus_runs(self) -> None:
        """C1Prim.addPrim after F4: 1# + I#3, 2.0## + D#4.0 + int2Double 4 = 10.0."""
        inner = Case(
            App("+##", (SlotRef("dx"), SlotRef("f"))),
            (("__DEFAULT", App("D#", (SlotRef("r"),))),),
            bound="r",
        )
        b = Binding(
            identity="C1Prim.addPrim",
            source_arity=4,
            slots=("i", "d", "ds", "ds1"),
            body=Unbox(
                "I#", "ds", "n",
                Unbox(
                    "D#", "ds1", "x",
                    Case(
                        App("+#", (SlotRef("i"), SlotRef("n"))),
                        (("__DEFAULT",
                          Case(
                              App("int2Double#", (SlotRef("sat_i"),)),
                              (("__DEFAULT",
                                Case(
                                    App("+##", (SlotRef("d"), SlotRef("x"))),
                                    (("__DEFAULT", inner),),
                                    bound="dx",
                                )),),
                              bound="f",
                          )),),
                        bound="sat_i",
                    ),
                ),
            ),
        )
        r = self._run(
            b,
            ["--set-long", "0=1", "--set-double", "1=2.0",
             "--set-I", "2=3", "--set-D", "3=4.0"],
        )
        self.assertEqual(_field(r.stdout, "ovalues"), "D:10.0")

    def test_unbox_I_hash(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.unboxI",
                slots=("ds",),
                body=Unbox("I#", "ds", "n", SlotRef("n")),
            ),
            ["--set-I", "0=42"],
        )
        self.assertEqual(_field(r.stdout, "values"), "42")

    def test_unbox_D_hash(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.unboxD",
                slots=("ds",),
                body=Unbox("D#", "ds", "n", SlotRef("n")),
            ),
            ["--set-D", "0=1.5"],
        )
        self.assertEqual(_field(r.stdout, "dvalues"), "1.5")

    def test_int_literal(self) -> None:
        r = self._run(
            Binding(identity="C1Prim.litI", slots=(), body=Lit("7#")),
            [],
        )
        self.assertEqual(_field(r.stdout, "values"), "7")

    def test_double_literal(self) -> None:
        # GHC Double# spelling is 1.5## (1.5# is Float#, refused).
        r = self._run(
            Binding(identity="C1Prim.litD", slots=(), body=Lit("1.5##")),
            [],
        )
        self.assertEqual(_field(r.stdout, "dvalues"), "1.5")

    def test_dotless_exponent_double_runs(self) -> None:
        """M7: 1e5## must not die as NumberFormatException inside Emit."""
        r = self._run(
            Binding(identity="C1Prim.litD", slots=(), body=Lit("1e5##")),
            [],
        )
        self.assertTrue(
            _field(r.stdout, "dvalues") in ("100000.0", "100000"),
            r.stdout,
        )

    def test_corpus_double_hash_literal_runs(self) -> None:
        r = self._run(
            Binding(identity="C1Prim.litD", slots=(), body=Lit("2.0##")),
            [],
        )
        self.assertEqual(_field(r.stdout, "dvalues"), "2.0")

    def test_add_of_literals(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.addLits",
                slots=(),
                body=App("+#", (Lit("1#"), Lit("2#"))),
            ),
            [],
        )
        self.assertEqual(_field(r.stdout, "values"), "3")

    def _pick_sum(self) -> Binding:
        # C5Unar-stg.txt:22 case us<TagProper> of tag { DEFAULT; 2# }
        return Binding(
            identity="C5Unar.pickSum",
            source_arity=1,
            slots=("us0", "us1"),
            body=Case(
                "us0",
                (
                    ("__DEFAULT", App("word2Int#", (SlotRef("us1"),))),
                    ("2#", Lit("0#")),
                ),
                bound="tag",
            ),
        )

    def test_pickSum_emits(self) -> None:
        data, _binary, _member = self._emit(self._pick_sum())
        self.assertTrue(data.startswith(b"\xca\xfe\xba\xbe"))

    def test_pickSum_tag_2_returns_zero(self) -> None:
        r = self._run(
            self._pick_sum(),
            ["--set-long", "0=2", "--set-long", "1=99"],
        )
        self.assertEqual(_field(r.stdout, "values"), "0")

    def test_pickSum_default_returns_payload(self) -> None:
        r = self._run(
            self._pick_sum(),
            ["--set-long", "0=0", "--set-long", "1=99"],
        )
        self.assertEqual(_field(r.stdout, "values"), "99")

    def test_branching_bound_shadows_and_runs(self) -> None:
        """H2: STG `of i` on a two-alt case. i=1,n=-1 is 0, not old i."""
        b = Binding(
            identity="C1Prim.shadow",
            slots=("i", "n"),
            body=Case(
                App("+#", (SlotRef("i"), SlotRef("n"))),
                (("0#", SlotRef("i")), ("__DEFAULT", SlotRef("i"))),
                bound="i",
            ),
        )
        r0 = self._run(b, ["--set-long", "0=1", "--set-long", "1=-1"])
        self.assertEqual(_field(r0.stdout, "values"), "0")
        r7 = self._run(b, ["--set-long", "0=3", "--set-long", "1=4"])
        self.assertEqual(_field(r7.stdout, "values"), "7")

    def test_branching_bound_without_shadow_runs(self) -> None:
        b = Binding(
            identity="C1Prim.tagOf",
            slots=("t",),
            body=Case(
                "t",
                (("0#", SlotRef("b")), ("__DEFAULT", SlotRef("b"))),
                bound="b",
            ),
        )
        r = self._run(b, ["--set-long", "0=0"])
        self.assertEqual(_field(r.stdout, "values"), "0")
        r = self._run(b, ["--set-long", "0=5"])
        self.assertEqual(_field(r.stdout, "values"), "5")

    def test_pickSum_scrutinee_above_2_32_is_not_tag_2(self) -> None:
        """F1: l2i turns 2^32+2 into 2, so tag 2# fires. Expected DEFAULT."""
        r = self._run(
            self._pick_sum(),
            ["--set-long", "0=4294967298", "--set-long", "1=99"],
        )
        self.assertEqual(_field(r.stdout, "values"), "99")

    def test_isZero_of_2_32_is_not_zero(self) -> None:
        """F1: case n of 0#; 2^32 truncated is 0. Expected 0 (false)."""
        r = self._run(
            Binding(
                identity="C1Prim.isZero",
                slots=("n",),
                body=Case(
                    "n",
                    (
                        ("0#", Lit("1#")),
                        ("__DEFAULT", Lit("0#")),
                    ),
                ),
            ),
            ["--set-long", "0=4294967296"],
        )
        self.assertEqual(_field(r.stdout, "values"), "0")

    def test_int_hash_and_default_case_tags_still_run(self) -> None:
        """Over-refusal control: admitted Int# and __DEFAULT still emit and run."""
        b = Binding(
            identity="C1Prim.pickSeven",
            slots=("n",),
            body=Case(
                "n",
                (("7#", Lit("1#")), ("__DEFAULT", Lit("0#"))),
            ),
        )
        r7 = self._run(b, ["--set-long", "0=7"])
        self.assertEqual(_field(r7.stdout, "values"), "1")
        r0 = self._run(b, ["--set-long", "0=0"])
        self.assertEqual(_field(r0.stdout, "values"), "0")

    def test_java_long_boundary_case_tags_still_run(self) -> None:
        """Over-refusal: Long.MIN_VALUE, Long.MAX_VALUE, and 0# still emit and run."""
        cases = (
            ("C1Prim.boundMin", "-9223372036854775808#", "-9223372036854775808"),
            ("C1Prim.boundMax", "9223372036854775807#", "9223372036854775807"),
            ("C1Prim.boundZero", "0#", "0"),
        )
        for identity, tag, value in cases:
            with self.subTest(tag=tag):
                b = Binding(
                    identity=identity,
                    slots=("n",),
                    body=Case(
                        "n",
                        ((tag, Lit("1#")), ("__DEFAULT", Lit("0#"))),
                    ),
                )
                hit = self._run(b, ["--set-long", f"0={value}"])
                self.assertEqual(_field(hit.stdout, "values"), "1")
                miss = self._run(b, ["--set-long", "0=1"])
                self.assertEqual(_field(miss.stdout, "values"), "0")

    def _swap_k(self) -> Binding:
        # k(x,y) = if x==0 then y else k(y,x)
        return Binding(
            identity="C4Rec.swapK",
            slots=("a", "b"),
            body=Jump("k", (SlotRef("a"), SlotRef("b"))),
            joins=(
                JoinBinder(
                    "k",
                    ("x", "y"),
                    Case(
                        "x",
                        (
                            ("0#", Ret((SlotRef("y"),))),
                            (
                                "__DEFAULT",
                                Jump("k", (SlotRef("y"), SlotRef("x"))),
                            ),
                        ),
                    ),
                ),
            ),
        )

    def test_self_jump_k_0_5_returns_5(self) -> None:
        r = self._run(self._swap_k(), ["--set-long", "0=0", "--set-long", "1=5"])
        self.assertEqual(_field(r.stdout, "values"), "5")

    def test_self_jump_permute_k_1_0_returns_1(self) -> None:
        """F2: sequential copy clobbers k(y,x). k(1,0) must become k(0,1)=1."""
        r = self._run(self._swap_k(), ["--set-long", "0=1", "--set-long", "1=0"])
        self.assertEqual(_field(r.stdout, "values"), "1")

    def test_jump_passes_a_boxed_value(self) -> None:
        """HIGH-3: copyLong drops Bank.getObj; a boxed join arg must survive."""
        r = self._run(
            Binding(
                identity="C1Prim.passBox",
                slots=("box",),
                body=Jump("k", (SlotRef("box"),)),
                joins=(JoinBinder("k", ("x",), Ret((SlotRef("x"),))),),
            ),
            ["--set-I", "0=42"],
        )
        self.assertEqual(_field(r.stdout, "ovalues"), "I:42")

    def test_jump_then_unbox_I(self) -> None:
        r = self._run(
            Binding(
                identity="C1Prim.jumpUnbox",
                slots=("box",),
                body=Jump("k", (SlotRef("box"),)),
                joins=(
                    JoinBinder("k", ("x",), Unbox("I#", "x", "n", SlotRef("n"))),
                ),
            ),
            ["--set-I", "0=42"],
        )
        self.assertEqual(_field(r.stdout, "values"), "42")

    def test_pair_of_boxed_values(self) -> None:
        r = self._run(
            Binding(
                identity="C5Unar.pairBox",
                slots=("a", "b"),
                body=App("(#,#)", (SlotRef("a"), SlotRef("b"))),
            ),
            ["--set-I", "0=10", "--set-I", "1=20"],
        )
        self.assertEqual(_field(r.stdout, "ovalues"), "I:10,I:20")


class DestAliasControlTests(unittest.TestCase):
    """Control: colliding ``(#,#)`` dests collapse 10,20 to 20,20.

    ``_Slots.alloc()`` never incrementing produces this IR. Mutating
    that method is DENY (``backend/lowering/``). The plant is a Block
    with dests (2,2), which is ALLOW (tests + emit).
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-exec-alias-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_aliased_pair_dests_collapse_components(self) -> None:
        named = name_entity("C5Unar.swapTup", FROZEN)
        planted = Block(
            identity="C5Unar.swapTup",
            name=named.qualified,
            params=(0, 1),
            body=(
                OpApply("(#,#)", (0, 1), (2, 2)),
                OpReturn((2, 2)),
            ),
        )
        data, binary, member = emit_block(planted, self.work / "alias")
        dest = self.work / "alias.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--set-long", "0=10",
                "--set-long", "1=20",
            ],
            capture_output=True,
            text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), "20,20")
        self.assertNotEqual(_field(r.stdout, "values"), "10,20")


if __name__ == "__main__":
    unittest.main()
