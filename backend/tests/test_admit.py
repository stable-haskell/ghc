#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC1: an unadmitted bundle cannot be lowered through the kernel.

Freeze §4: plant the malformed input, observe refusal, restore the pass.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(BACKEND))
sys.path.insert(0, str(ROOT / "patches" / "ghc" / "jstg"))

import features  # noqa: E402
from admit.admit import Admitted, Refusal, admit, lower_bundle  # noqa: E402
from lowering.ir import App, Binding, SlotRef  # noqa: E402

FROZEN = "ab" * 32
GOLDEN = (ROOT / "patches" / "ghc" / "corpus" / "observed" / "bundle.txt").read_text(
    encoding="utf-8"
)


def _swap() -> Binding:
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us1"), SlotRef("us0"))),
    )


class MagicTests(unittest.TestCase):
    def test_wrong_magic_is_refused_then_restored(self) -> None:
        planted = "NOT-A-JSTG-DOCUMENT\n" + "\n".join(GOLDEN.split("\n")[1:])
        with self.assertRaises(Refusal) as ctx:
            lower_bundle(planted, _swap(), FROZEN)
        self.assertEqual(ctx.exception.rule, "R1.2")
        self.assertIn(features.MAGIC, ctx.exception.reason)
        self.assertIn("NOT-A-JSTG-DOCUMENT", ctx.exception.reason)
        block = lower_bundle(GOLDEN, _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")

    def test_empty_bundle_is_refused(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            admit("")
        self.assertEqual(ctx.exception.rule, "R1.2")


class FeatureMismatchTests(unittest.TestCase):
    def test_requires_is_refused_because_SUPPORTED_FEATURES_is_empty(self) -> None:
        self.assertEqual(features.SUPPORTED_FEATURES, frozenset())
        planted = GOLDEN.replace(
            "scheme=module.occ\n",
            "scheme=module.occ\nrequires=safepoints\n",
            1,
        )
        with self.assertRaises(Refusal) as ctx:
            lower_bundle(planted, _swap(), FROZEN)
        self.assertEqual(ctx.exception.rule, "R2.6")
        self.assertIn("safepoints", ctx.exception.reason)
        block = lower_bundle(GOLDEN, _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")

    def test_empty_requires_is_also_refused(self) -> None:
        planted = GOLDEN.replace(
            "scheme=module.occ\n",
            "scheme=module.occ\nrequires=\n",
            1,
        )
        with self.assertRaises(Refusal) as ctx:
            admit(planted)
        self.assertEqual(ctx.exception.rule, "R2.6")


class ValidationTests(unittest.TestCase):
    def test_a_validation_error_is_refused_naming_the_rule(self) -> None:
        planted = GOLDEN.replace(
            "export\tC7Reject.inspect\n",
            "export\tC7Reject.inspect\nexport\tGhost.f\n",
            1,
        )
        with self.assertRaises(Refusal) as ctx:
            lower_bundle(planted, _swap(), FROZEN)
        self.assertEqual(ctx.exception.rule, "R2.2")
        self.assertIn("R2.2", ctx.exception.reason)
        self.assertIn("Ghost", ctx.exception.reason)
        block = lower_bundle(GOLDEN, _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")


class KernelEntryTests(unittest.TestCase):
    def test_unadmitted_bundle_never_reaches_lower(self) -> None:
        """THE control: lowering an unadmitted bundle is impossible here."""
        planted = "NOT-A-JSTG-DOCUMENT\nkind=x\n"
        calls: list[str] = []
        import importlib
        gate = importlib.import_module("admit.admit")
        real = gate.lower

        def wrapped(*args, **kwargs):
            calls.append("lower")
            return real(*args, **kwargs)

        gate.lower = wrapped  # type: ignore[method-assign]
        try:
            with self.assertRaises(Refusal):
                gate.lower_bundle(planted, _swap(), FROZEN)
            self.assertEqual(calls, [], "lower() ran on an unadmitted bundle")
            block = gate.lower_bundle(GOLDEN, _swap(), FROZEN)
            self.assertEqual(calls, ["lower"])
            self.assertEqual(block.identity, "C5Unar.swapTup")
        finally:
            gate.lower = real  # type: ignore[method-assign]

    def test_admit_returns_only_Admitted(self) -> None:
        a = admit(GOLDEN)
        self.assertIsInstance(a, Admitted)
        self.assertEqual(a.bundle.magic, features.MAGIC)

    def test_a_non_Admitted_token_cannot_lower(self) -> None:
        from admit.admit import lower_admitted
        with self.assertRaises(Refusal) as ctx:
            lower_admitted(GOLDEN, _swap(), FROZEN)  # type: ignore[arg-type]
        self.assertEqual(ctx.exception.rule, "AC1")

    def test_refusal_is_typed_not_a_crash(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            admit("NOT-A-JSTG-DOCUMENT\n")
        self.assertIsInstance(ctx.exception, Refusal)
        self.assertFalse(isinstance(ctx.exception, KeyError))
        self.assertTrue(ctx.exception.reason)

    def test_forged_Admitted_is_refused(self) -> None:
        """M2: a public dataclass is not a check. Only admit() seals the token."""
        import canonical
        from admit.admit import lower_admitted

        forged = Admitted(
            bundle=canonical.parse("TOTAL-GARBAGE\nexport\tGhost.f\n"),
        )
        ghost = Binding(
            identity="Ghost.f",
            slots=("a", "b"),
            body=App("+#", (SlotRef("a"), SlotRef("b"))),
        )
        with self.assertRaises(Refusal) as ctx:
            lower_admitted(forged, ghost, FROZEN)
        self.assertEqual(ctx.exception.rule, "AC1")
        self.assertIn("admit", str(ctx.exception).lower())
        block = lower_admitted(admit(GOLDEN), _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")

    def test_refuse_status_is_not_admitted_for_lowering(self) -> None:
        """M3: C7Reject.inspect is exported but the module status is REFUSE."""
        inspect = Binding(
            identity="C7Reject.inspect",
            slots=("a", "b"),
            body=App("+#", (SlotRef("a"), SlotRef("b"))),
        )
        with self.assertRaises(Refusal) as ctx:
            lower_bundle(GOLDEN, inspect, FROZEN)
        self.assertIn("C7Reject.inspect", str(ctx.exception))
        self.assertIn("REFUSE", str(ctx.exception))
        self.assertIn("unpackClosure#", str(ctx.exception))
        block = lower_bundle(GOLDEN, _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")

    def test_ghost_identity_is_refused_even_when_the_bundle_is_golden(self) -> None:
        """F5: admit the text, then lower Ghost.f — not an export."""
        ghost = Binding(
            identity="Ghost.f",
            slots=("a", "b"),
            body=App("+#", (SlotRef("a"), SlotRef("b"))),
        )
        with self.assertRaises(Refusal) as ctx:
            lower_bundle(GOLDEN, ghost, FROZEN)
        self.assertEqual(ctx.exception.rule, "AC1")
        self.assertIn("Ghost.f", str(ctx.exception))
        self.assertIn("export", str(ctx.exception).lower())
        block = lower_bundle(GOLDEN, _swap(), FROZEN)
        self.assertEqual(block.identity, "C5Unar.swapTup")


if __name__ == "__main__":
    unittest.main()
