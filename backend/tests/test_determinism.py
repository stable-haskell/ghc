#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC2: emitted class bytes are identical across N clean builds.

N=20 runs from a fresh cwd, a fresh TMPDIR, and a distinct PYTHONHASHSEED.
20 builds produced 0 variations. That is a COUNT, not a rate: repeated
emissions of one fixture in one process are not independent draws, so the
rule of three does not apply and no probability bound is claimed. Never
"deterministic" unqualified (GOAL-0004-NAMING-AND-LINK-MANIFEST.md §4;
GOAL-0004-FREEZE.md §3).

The comparison is the classfile bytes, not a digest of a digest.

Controls observed failing, then restored:

* a SourceFile attribute built from user.dir + nanoTime()
* join emission ordered by hash() of the join label
* method order following block presentation order (F3)

Method order is fixed TWICE and independently: emit.py sorts by member name
before encoding, and Emit.java sorts again before writing. Either alone
determines the order, so perturbing ONE site leaves this test green. A
mutation control on method order must perturb BOTH or it proves nothing.
Measured 2026-09-07: single-site controls survived; the two-site control
gave 10 variations in 20 builds. See
oracle/0004/evidence/2026-09-07-ac2-determinism-control/.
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


def _fixture_blocks():
    from lowering.ir import App, Binding, JoinBinder, Jump, Lit, Ret, SlotRef
    from lowering.lower import lower

    odd = JoinBinder("odd", ("k",), Ret((SlotRef("k"),)))
    even = JoinBinder("even", ("k",), Jump("odd", (SlotRef("k"),)))
    parity = Binding(
        "C4Rec.parity",
        ("n",),
        Jump("odd", (SlotRef("n"),)),
        (odd, even),
    )
    lit = Binding("C4Rec.litI", slots=(), body=Lit("7#"))
    add = Binding(
        identity="C1Prim.addPrim",
        slots=("a", "b"),
        body=App("+#", (SlotRef("a"), SlotRef("b"))),
    )
    # Two methods of C4Rec in one class, plus a second module class so
    # emit_class grouping is part of the bytes under comparison.
    return [lower(parity, FROZEN), lower(lit, FROZEN)], [lower(add, FROZEN)]


def _emit_once(out: Path, cp: Path) -> None:
    from emit.emit import emit_class

    c4, c1 = _fixture_blocks()
    # F3: presentation order is not an input. PYTHONHASHSEED already
    # varies per run; use it to permute C4Rec's two methods so a
    # list-order emitter cannot hide behind a fixed fixture.
    seed = int(os.environ.get("PYTHONHASHSEED", "0") or "0")
    if seed % 2 == 1:
        c4 = list(reversed(c4))
    work = Path(os.environ.get("TMPDIR", str(out.parent))) / "emit-work"
    a, _, _ = emit_class(c4, work / "c4", cp)
    b, _, _ = emit_class(c1, work / "c1", cp)
    out.write_bytes(a + b)


class DeterminismTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from emit.emit import compile_skeleton

        cls.work = Path(tempfile.mkdtemp(prefix="jvm-det-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_n_clean_emits_are_byte_identical(self) -> None:
        """0 variations in 20 builds -- a count over one fixture, not a rate."""
        blobs: list[bytes] = []
        for i in range(N):
            cwd = Path(tempfile.mkdtemp(prefix=f"jvm-det-cwd-{i}-"))
            tmp = Path(tempfile.mkdtemp(prefix=f"jvm-det-tmp-{i}-"))
            dest = tmp / "out.bin"
            env = os.environ.copy()
            env["PYTHONHASHSEED"] = str((i + 1) * 17)
            env["TMPDIR"] = str(tmp)
            env["PYTHONPATH"] = str(BACKEND)
            r = subprocess.run(
                [
                    sys.executable,
                    str(HERE / "test_determinism.py"),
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

    def test_emit_class_bytes_do_not_depend_on_presentation_order(self) -> None:
        """F3: emit_class((add, mki)) and emit_class((mki, add)) must match."""
        from emit.emit import emit_class
        from lowering.ir import App, Binding, SlotRef
        from lowering.lower import lower

        add = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        mki = lower(
            Binding(
                identity="C1Prim.mkI",
                slots=("n",),
                body=App("I#", (SlotRef("n"),)),
            ),
            FROZEN,
        )
        a, _, _ = emit_class((add, mki), self.work / "ab", self.cp)
        b, _, _ = emit_class((mki, add), self.work / "ba", self.cp)
        self.assertEqual(a, b, f"byte-identical=False sizes={len(a)},{len(b)}")


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "--emit-once":
        _emit_once(Path(sys.argv[2]), Path(sys.argv[3]))
    else:
        unittest.main()
