#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC4 adversarial corpus: size, identifiers, links, profile.

Each case is a typed refusal or a correct split/emit. Never a crash,
never silence. spikes/classfile is precedent and is not imported.

Uncovered (GOAL-0004-FREEZE.md §2): a single CASE over the 8000-byte
budget (split/plan states that bound); class names beyond the frozen
naming encoding.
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

from emit.emit import compile_skeleton, emit_block, emit_class, inspect_sizes  # noqa: E402
from lowering.ir import App, Binding, Block, Lit, OpApply, OpLit, OpReturn, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402
from naming.manifest import Manifest, LinkEntry, build_manifest, check  # noqa: E402
from naming.names import Refusal as NameRefusal, name_entity  # noqa: E402
from split.plan import (  # noqa: E402
    POOL_MAX,
    SPLIT_BLOCK_MAX,
    Refusal as SplitRefusal,
    estimate_block,
    plan_block,
)

FROZEN = "ab" * 32
OTHER = "cd" * 32
JAVA = os.environ.get("JAVA", "java")
N_OVER = SPLIT_BLOCK_MAX // 12 + 80

HOSTILE = (
    "C1Prim.foldr'",
    "C1Prim.$tc",
    "C1Prim.$tc'One1",
    "C1Prim.$d",
    "C1Prim.a$b'c",
    "C1Prim.a_b",
)


def _chain(n: int) -> Block:
    ops = tuple(OpApply("+#", (0, 1), (1,)) for _ in range(n)) + (OpReturn((1,)),)
    named = name_entity("C1Prim.addPrim", FROZEN)
    return Block(
        identity="C1Prim.addPrim",
        name=named.qualified,
        params=(0, 1),
        body=ops,
    )


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= in {stdout!r}")


class OversizedFunctionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ac4-sz-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        cls.block = _chain(N_OVER)

    def test_oversized_function_splits_emits_and_runs(self) -> None:
        self.assertGreater(estimate_block(self.block), SPLIT_BLOCK_MAX)
        plan = plan_block(self.block)
        self.assertGreater(len(plan.shards), 1)
        data, binary, members = emit_class(
            plan.blocks,
            self.work / "split",
            self.cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        sizes = inspect_sizes(data, self.work / "sz", self.cp)
        self.assertLessEqual(sizes["pool"], POOL_MAX)
        for s in plan.shards:
            self.assertLessEqual(sizes[members[s.index]], SPLIT_BLOCK_MAX, sizes)
        dest = self.work / "run.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", members[0],
                "--set-long", "0=1",
                "--set-long", "1=0",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), str(N_OVER))

    def test_unsplit_oversized_is_over_budget(self) -> None:
        """Control: the fixture really is over 8000 without the plan."""
        data, _b, member = emit_block(self.block, self.work / "unsplit", self.cp)
        sizes = inspect_sizes(data, self.work / "unsplit-sz", self.cp)
        self.assertGreater(sizes[member], SPLIT_BLOCK_MAX, sizes)


class OversizedModuleTests(unittest.TestCase):
    def test_many_bindings_of_one_module_emit_and_load(self) -> None:
        work = Path(tempfile.mkdtemp(prefix="jvm-ac4-mod-"))
        cp = compile_skeleton(work / "cp")
        blocks = []
        for i in range(40):
            b = Binding(
                identity=f"C1Prim.f{i}",
                slots=(),
                body=Lit("1#"),
            )
            blocks.append(lower(b, FROZEN))
        data, binary, members = emit_class(blocks, work / "mod", cp)
        self.assertEqual(len(members), 40)
        sizes = inspect_sizes(data, work / "sz", cp)
        self.assertLessEqual(sizes["pool"], POOL_MAX)
        dest = work / "run.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", members[0],
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", members[-1],
                "--load-only",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)


class PoolPressureTests(unittest.TestCase):
    def test_many_unique_lits_emit_under_pool_max(self) -> None:
        work = Path(tempfile.mkdtemp(prefix="jvm-ac4-pool-"))
        cp = compile_skeleton(work / "cp")
        ops = tuple(OpLit(f"{i}#", i) for i in range(400)) + (OpReturn((0,)),)
        named = name_entity("C1Prim.lits", FROZEN)
        block = Block(
            identity="C1Prim.lits",
            name=named.qualified,
            params=(),
            body=ops,
        )
        plan = plan_block(block)
        data, _b, members = emit_class(
            plan.blocks, work / "pool", cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        sizes = inspect_sizes(data, work / "sz", cp)
        self.assertLessEqual(sizes["pool"], POOL_MAX, sizes)
        self.assertGreater(sizes["pool"], 30)

    def test_pool_estimate_over_max_is_a_typed_refusal(self) -> None:
        """Control: enough unique lits that the plan refuses POOL_MAX."""
        n = 33000
        ops = tuple(OpLit(f"{i}#", 0) for i in range(n)) + (OpReturn((0,)),)
        named = name_entity("C1Prim.lits", FROZEN)
        block = Block(
            identity="C1Prim.lits",
            name=named.qualified,
            params=(),
            body=ops,
        )
        with self.assertRaises(SplitRefusal) as ctx:
            plan_block(block)
        self.assertIn("POOL_MAX", str(ctx.exception))


class HostileIdentifierTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ac4-id-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_r23_alphabet_identities_emit_and_run(self) -> None:
        for ident in HOSTILE:
            with self.subTest(ident=ident):
                named = name_entity(ident, FROZEN)
                self.assertIn("$", named.member_name)
                block = lower(
                    Binding(identity=ident, slots=(), body=Lit("7#")),
                    FROZEN,
                )
                data, binary, member = emit_block(
                    block, self.work / ident.replace(".", "_"), self.cp,
                )
                dest = self.work / "id.class"
                dest.write_bytes(data)
                r = subprocess.run(
                    [
                        JAVA, "-Xverify:all", "-cp", str(self.cp),
                        "ghcjvm.runtime.Launch",
                        "--bytes", str(dest),
                        "--name", binary,
                        "--method", member,
                    ],
                    capture_output=True, text=True,
                )
                self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
                self.assertEqual(_field(r.stdout, "values"), "7")

    def test_an_identity_outside_r23_is_a_typed_refusal(self) -> None:
        """Control: not an admitted identity, not a crash."""
        for ident in ("", "no-dot", "Data.List.head", "1Bad.x", "C1Prim.123"):
            with self.subTest(ident=ident):
                with self.assertRaises(NameRefusal):
                    name_entity(ident, FROZEN)


class LinkAndProfileTests(unittest.TestCase):
    BUNDLE = (
        "C1Prim.addPrim",
        "C2Data.size",
        "C5Unar.swapTup",
    )

    def test_missing_is_a_typed_refusal_not_silence(self) -> None:
        m = build_manifest(self.BUNDLE, FROZEN)
        dropped = Manifest(
            profile=m.profile,
            entries=tuple(e for e in m.entries if e.identity != "C2Data.size"),
        )
        r = check(self.BUNDLE, dropped, FROZEN)
        self.assertTrue(r.errors, "missing link was silent")
        self.assertTrue(any(e.rule == "missing" for e in r.errors))
        self.assertEqual(check(self.BUNDLE, m, FROZEN).errors, [])

    def test_duplicate_is_a_typed_refusal_not_silence(self) -> None:
        m = build_manifest(self.BUNDLE, FROZEN)
        stolen = m.entries[0].name
        planted = []
        for e in m.entries:
            if e.identity == "C2Data.size":
                planted.append(LinkEntry(e.identity, stolen, e.shard, e.profile))
            else:
                planted.append(e)
        r = check(self.BUNDLE, Manifest(m.profile, tuple(planted)), FROZEN)
        self.assertTrue(r.errors, "duplicate link was silent")
        self.assertTrue(any(e.rule == "duplicate" for e in r.errors))

    def test_profile_mismatch_is_a_typed_refusal_not_silence(self) -> None:
        m = build_manifest(self.BUNDLE, FROZEN)
        planted = []
        for e in m.entries:
            if e.identity == "C1Prim.addPrim":
                planted.append(LinkEntry(e.identity, e.name, e.shard, OTHER))
            else:
                planted.append(e)
        r = check(self.BUNDLE, Manifest(m.profile, tuple(planted)), FROZEN)
        self.assertTrue(r.errors, "profile mismatch was silent")
        self.assertTrue(any(e.rule == "profile" for e in r.errors))


if __name__ == "__main__":
    unittest.main()
