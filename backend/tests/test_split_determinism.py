#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC2 for a split input: plan text and class bytes across N clean builds.

N=20 runs from a fresh cwd, a fresh TMPDIR, and a distinct PYTHONHASHSEED.
20 builds produced 0 variations -- a COUNT over one fixture, not a rate.
Repeated emissions are not independent draws, so the rule of three does not
apply here
(GOAL-0004-FREEZE.md §3). Comparison is bytes, not a digest of a digest.

The input is an oversized +# chain so the plan actually shards.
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

N = 20
OBSERVED = "0 variations in 20 builds"  # a count; see the module docstring
FROZEN = "ab" * 32


def _oversized():
    from lowering.ir import Block, OpApply, OpReturn
    from naming.names import name_entity
    from split.plan import SPLIT_BLOCK_MAX

    n = SPLIT_BLOCK_MAX // 12 + 80
    ops = tuple(OpApply("+#", (0, 1), (1,)) for _ in range(n)) + (OpReturn((1,)),)
    named = name_entity("C1Prim.addPrim", FROZEN)
    return Block(
        identity="C1Prim.addPrim",
        name=named.qualified,
        params=(0, 1),
        body=ops,
    )


def _emit_once(out: Path, cp: Path) -> None:
    from emit.emit import emit_class
    from split.plan import plan_block, plan_text

    block = _oversized()
    plan = plan_block(block)
    work = Path(os.environ.get("TMPDIR", str(out.parent))) / "emit-work"
    data, _, _ = emit_class(
        plan.blocks,
        work / "split",
        cp,
        continues=tuple(s.continue_to for s in plan.shards),
    )
    text = plan_text(plan).encode("utf-8")
    out.write_bytes(len(text).to_bytes(4, "big") + text + data)


class SplitDeterminismTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from emit.emit import compile_skeleton

        cls.work = Path(tempfile.mkdtemp(prefix="jvm-sdet-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_n_clean_split_emits_are_byte_identical(self) -> None:
        """0 variations in 20 builds -- a count over one fixture, not a rate."""
        blobs: list[bytes] = []
        for i in range(N):
            cwd = Path(tempfile.mkdtemp(prefix=f"jvm-sdet-cwd-{i}-"))
            tmp = Path(tempfile.mkdtemp(prefix=f"jvm-sdet-tmp-{i}-"))
            dest = tmp / "out.bin"
            env = os.environ.copy()
            env["PYTHONHASHSEED"] = str((i + 1) * 17)
            env["TMPDIR"] = str(tmp)
            env["PYTHONPATH"] = str(BACKEND)
            r = subprocess.run(
                [
                    sys.executable,
                    str(HERE / "test_split_determinism.py"),
                    "--emit-once",
                    str(dest),
                    str(self.cp),
                ],
                cwd=str(cwd),
                env=env,
                capture_output=True,
                text=True,
            )
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            blobs.append(dest.read_bytes())
            self.assertTrue(blobs[-1], "empty emit")

        first = blobs[0]
        variants = sum(1 for b in blobs if b != first)
        self.assertEqual(
            variants,
            0,
            f"{variants} variations in {N} builds ({OBSERVED}); "
            f"sizes={[len(b) for b in blobs]}",
        )
        self.assertEqual(len(blobs), N)


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "--emit-once":
        _emit_once(Path(sys.argv[2]), Path(sys.argv[3]))
    else:
        unittest.main()
