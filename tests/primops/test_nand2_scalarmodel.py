# SPDX-License-Identifier: Apache-2.0
"""Scalar-model tests for the parked NAND2 Haskell corpus (Goal 0024).

Staged: pure stdlib Python, no GHC/java/nix/network/sandbox. The Haskell
corpus under test (tests/primops/fixtures/nand2-proof/*.hs) is
blocked-on-nand-adoption and parked unexecuted; this suite pins the NAND
semantics, the scalar model's folds, hand-verified regression values,
and the parked-source lints. The authoring lane (Lane D) performed no
execution; the coordinator runs all qualification.

Run: `python3 -m unittest tests.primops.test_nand2_scalarmodel -v`
from the repository root.
"""

from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests" / "primops" / "fixtures" / "nand2-proof"
MODEL_PATH = FIXTURES / "Nand2ScalarModel.py"


def load_model():
    spec = importlib.util.spec_from_file_location("Nand2ScalarModel", MODEL_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["Nand2ScalarModel"] = module
    spec.loader.exec_module(module)
    return module


M = load_model()

SINGLE_KINDS = ("arr", "addr")
SEQ_KINDS = ("seq-arr", "seq-addr")


def arm_pairs():
    """Parsed (num, worker, arg, spec) rows from the parked entry."""
    specs = M.nand_specs()
    entry_text = (FIXTURES / "Nand2Entry.hs").read_text(encoding="utf-8")
    arms, problems = M.parse_arms(entry_text)
    assert not problems, problems
    return [(num, worker, arg, specs[worker]) for num, worker, arg in arms]


class NandSemanticsTest(unittest.TestCase):
    def test_two_concrete_names(self) -> None:
        self.assertEqual(M.concrete_names(),
                         {"fetchNandIntArray#", "fetchNandWordAddr#"})

    def test_nand_truth_table(self) -> None:
        # D5: new = ~(old & operand); independently hand-computed.
        nand = M.nand_new
        self.assertEqual(nand(0, 0), -1)
        self.assertEqual(nand(-1, -1), 0)
        self.assertEqual(nand(M.MAX_I64, -1), M.MIN_I64)
        self.assertEqual(nand(M.MIN_I64, -1), M.MAX_I64)
        self.assertEqual(nand(M.ALT0, M.ALT1), -1)
        self.assertEqual(nand(M.ALT1, M.ALT0), -1)
        self.assertEqual(nand(M.ALT1, M.ALT1), M.ALT0)
        self.assertEqual(nand(M.MAX_I64, 0), -1)

    def test_return_old_distinct_all_arms(self) -> None:
        # Every NAND stage returns an old witness distinct from the new
        # cell value, so return-new mutants fail the fold.
        for num, worker, arg, spec in arm_pairs():
            with self.subTest(arm=num, worker=worker):
                init = M.spec_init(spec)
                if spec[0] in SINGLE_KINDS + ("guard-arr", "guard-addr"):
                    self.assertNotEqual(M.nand_new(init, arg), init)
                else:
                    mid = M.nand_new(init, M.spec_k1(spec))
                    self.assertNotEqual(mid, init)
                    self.assertNotEqual(M.nand_new(mid, arg), mid)

    def test_nand_never_equals_and(self) -> None:
        # NAND is complement-of-AND: no arm can confuse the two.
        for num, worker, arg, spec in arm_pairs():
            with self.subTest(arm=num, worker=worker):
                init = M.spec_init(spec)
                and_v = M.to_signed64(M.to_unsigned64(init) & M.to_unsigned64(arg))
                self.assertNotEqual(M.nand_new(init, arg), and_v)

    def test_suite_discriminates_or_xor_returnnew(self) -> None:
        # Single-stage arms: at least one arm fails each of the
        # OR-instead-of-NAND, XOR-instead-of-NAND, and return-new folds.
        # (Complementary masks make OR agree with NAND on arms 4/10/18 by
        # construction, so OR discrimination is suite-level, not per-arm.)
        pairs = [(M.spec_init(spec), arg) for _, _, arg, spec in arm_pairs()
                 if spec[0] in SINGLE_KINDS]

        def mutant_fold(kind: str, init: int, op: int) -> int:
            u = M.to_unsigned64
            if kind == "or":
                return M.add64(init, M.to_signed64(u(init) | u(op)))
            if kind == "xor":
                return M.add64(init, M.to_signed64(u(init) ^ u(op)))
            if kind == "new":
                new = M.nand_new(init, op)
                return M.add64(new, new)
            raise AssertionError(kind)

        for kind in ("or", "xor", "new"):
            with self.subTest(confusion=kind):
                good = M.add64
                ok = any(good(i, M.nand_new(i, k)) != mutant_fold(kind, i, k)
                         for i, k in pairs)
                self.assertTrue(ok, kind)

    def test_word_int_same_bits(self) -> None:
        # Int/Word interpretation differs, never the bitwise update: the
        # unsigned image recomputed independently here matches nand_new.
        for num, worker, arg, spec in arm_pairs():
            with self.subTest(arm=num, worker=worker):
                init = M.spec_init(spec)
                expect = (~(M.to_unsigned64(init) & M.to_unsigned64(arg))) & M.MASK64
                self.assertEqual(M.to_unsigned64(M.nand_new(init, arg)), expect)
                if spec[0] in SEQ_KINDS:
                    mid = M.nand_new(init, M.spec_k1(spec))
                    expect2 = (~(M.to_unsigned64(mid) & M.to_unsigned64(arg))) & M.MASK64
                    self.assertEqual(M.to_unsigned64(M.nand_new(mid, arg)), expect2)

    def test_values_in_int64_range(self) -> None:
        lo, hi = M.MIN_I64, M.MAX_I64
        specs = M.nand_specs()
        vals = [M.ALT0, M.ALT1, M.SENT1, M.SENT2, M.SEQ_K1]
        vals += [M.spec_init(s) for s in specs.values()]
        vals += [arg for _, _, arg, _ in arm_pairs()]
        vals += [M.spec_k1(s) for s in specs.values() if s[0] in SEQ_KINDS]
        for v in vals:
            self.assertGreaterEqual(v, lo)
            self.assertLessEqual(v, hi)

    def test_to_signed64_roundtrip(self) -> None:
        for v in (0, 1, -1, M.MAX_I64, M.MIN_I64, M.ALT0, M.ALT1,
                  M.SENT1, M.SENT2):
            self.assertEqual(M.to_signed64(M.to_unsigned64(v)), v)
        self.assertEqual(M.to_signed64(M.MAX_I64 + 1), M.MIN_I64)


class ModelAgreementTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.specs = M.nand_specs()
        entry_text = (FIXTURES / "Nand2Entry.hs").read_text(encoding="utf-8")
        cls.arms, problems = M.parse_arms(entry_text)
        assert not problems, problems

    def test_all_arms_agree(self) -> None:
        self.assertEqual(len(self.arms), 25)
        for num, worker, arg in self.arms:
            with self.subTest(arm=num, worker=worker):
                spec = self.specs[worker]
                self.assertEqual(M.simulate(spec, arg), M.closedform(worker, spec, arg))

    def test_hand_verified_regression_pins(self) -> None:
        # Independently hand-computed folds: singles old +# new, sequentials
        # old1 +# old2 +# final, sentinels old +# new +# 2, all wrapping.
        by_arm = {(w, a): M.closedform(w, self.specs[w], a) for _, w, a in self.arms}
        a0, a1 = M.ALT0, M.ALT1
        self.assertEqual(by_arm[("nhZero", 0)], -1)              # 0 +# -1
        self.assertEqual(by_arm[("nhOnes", -1)], -1)             # -1 +# 0
        self.assertEqual(by_arm[("nhMax", -1)], -1)              # MAX +# MIN
        self.assertEqual(by_arm[("nhMin", -1)], -1)              # MIN +# MAX
        self.assertEqual(by_arm[("nhAlt0", a1)], 1085102592571150094)   # ALT0 +# -1
        self.assertEqual(by_arm[("nhAlt1", a0)], -1085102592571150097)  # ALT1 +# -1
        self.assertEqual(by_arm[("npZero", 0)], -1)
        self.assertEqual(by_arm[("npOnes", -1)], -1)
        self.assertEqual(by_arm[("npMax", -1)], -1)
        self.assertEqual(by_arm[("npMin", -1)], -1)
        self.assertEqual(by_arm[("npAlt0", a1)], 1085102592571150094)
        self.assertEqual(by_arm[("npAlt1", a0)], -1085102592571150097)
        self.assertEqual(by_arm[("nxHeap2", a1)], -1)            # ALT1 +# ALT0
        self.assertEqual(by_arm[("nxPin3", 0)], 9223372036854775806)    # MAX +# -1
        self.assertEqual(by_arm[("naZero", 0)], -1)
        self.assertEqual(by_arm[("naOnes", -1)], -1)
        self.assertEqual(by_arm[("naMax", -1)], -1)
        self.assertEqual(by_arm[("naMin", -1)], -1)
        self.assertEqual(by_arm[("naAlt0", a1)], 1085102592571150094)
        self.assertEqual(by_arm[("naAlt1", a0)], -1085102592571150097)
        self.assertEqual(by_arm[("nsHeap", a1)], 1085102592571150094)   # 0+#-1+#ALT0
        self.assertEqual(by_arm[("nsPin", a1)], 1085102592571150094)
        self.assertEqual(by_arm[("nsAddr", a1)], 1085102592571150094)
        self.assertEqual(by_arm[("ngHeap", a0)], 1)              # 0 +# -1 +# 2
        self.assertEqual(by_arm[("ngAddr", a0)], 1)

    def test_cross_rep_fold_agreement(self) -> None:
        # Same (init, operand) pattern folds identically across heap,
        # pinned, and Addr reps (bit-identity, D5).
        by_arm = {(w, a): M.closedform(w, self.specs[w], a) for _, w, a in self.arms}
        a0, a1 = M.ALT0, M.ALT1
        groups = [
            [("nhZero", 0), ("npZero", 0), ("naZero", 0)],
            [("nhOnes", -1), ("npOnes", -1), ("naOnes", -1)],
            [("nhMax", -1), ("npMax", -1), ("naMax", -1)],
            [("nhMin", -1), ("npMin", -1), ("naMin", -1)],
            [("nhAlt0", a1), ("npAlt0", a1), ("naAlt0", a1)],
            [("nhAlt1", a0), ("npAlt1", a0), ("naAlt1", a0)],
            [("nsHeap", a1), ("nsPin", a1), ("nsAddr", a1)],
            [("ngHeap", a0), ("ngAddr", a0)],
        ]
        for g in groups:
            with self.subTest(group=[w for w, _ in g]):
                self.assertEqual(len({by_arm[p] for p in g}), 1)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nand2-model-") as d1, \
                tempfile.TemporaryDirectory(prefix="nand2-model-") as d2:
            argv = sys.argv
            try:
                sys.argv = ["model", "--outroot", d1]
                self.assertEqual(M.main(), 0)
                sys.argv = ["model", "--outroot", d2]
                self.assertEqual(M.main(), 0)
            finally:
                sys.argv = argv
            for name in ("expected.json", "coverage.json", "lint.json"):
                a = (Path(d1) / name).read_text(encoding="utf-8")
                b = (Path(d2) / name).read_text(encoding="utf-8")
                self.assertEqual(a, b, name)

    def test_expected_json_shape(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nand2-model-") as d:
            argv = sys.argv
            try:
                sys.argv = ["model", "--outroot", d]
                self.assertEqual(M.main(), 0)
            finally:
                sys.argv = argv
            expected = json.loads((Path(d) / "expected.json").read_text(encoding="utf-8"))
            self.assertEqual(expected["count"], 25)
            self.assertEqual(set(expected["arms"]), {str(n) for n in range(25)})


class ParkedSourceLintTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.slice_text = (FIXTURES / "Nand2Slice.hs").read_text(encoding="utf-8")
        cls.entry_text = (FIXTURES / "Nand2Entry.hs").read_text(encoding="utf-8")
        cls.main_text = (FIXTURES / "Nand2NativeMain.hs").read_text(encoding="utf-8")
        cls.model_text = (FIXTURES / "Nand2Model.hs").read_text(encoding="utf-8")
        cls.modelmain_text = (FIXTURES / "Nand2ModelMain.hs").read_text(encoding="utf-8")

    def test_no_unknown_hash_tokens(self) -> None:
        bad = M.lint_hash_tokens(("Slice", self.slice_text), ("Entry", self.entry_text),
                                 ("Main", self.main_text), ("Model", self.model_text),
                                 ("ModelMain", self.modelmain_text))
        self.assertEqual(bad, [])

    def test_full_2_coverage(self) -> None:
        counts, missing = M.lint_coverage(self.slice_text)
        self.assertEqual(missing, [])
        self.assertEqual(sum(1 for c in counts.values() if c > 0), 2)
        # 17 array workers cite fetchNandIntArray# 19x + 1 import;
        # 8 Addr workers cite fetchNandWordAddr# 9x + 1 import.
        self.assertEqual(counts, {"fetchNandIntArray#": 20, "fetchNandWordAddr#": 10})

    def test_worker_shapes_match_spec(self) -> None:
        specs = M.nand_specs()
        self.assertEqual(M.lint_worker_shapes(self.slice_text, specs), [])

    def test_entry_arms_exact(self) -> None:
        arms, problems = M.parse_arms(self.entry_text)
        self.assertEqual(problems, [])
        self.assertEqual([a for a, _, _ in arms], list(range(25)))

    def test_entry_uses_every_worker(self) -> None:
        arms, _ = M.parse_arms(self.entry_text)
        used = {w for _, w, _ in arms}
        self.assertEqual(used, set(M.nand_specs()))

    def test_default_probe_agreement(self) -> None:
        self.assertEqual(
            M.lint_defaults(self.entry_text, self.main_text,
                            self.model_text, self.modelmain_text), [])

    def test_balanced_delimiters(self) -> None:
        for label, text in (("Slice", self.slice_text), ("Entry", self.entry_text),
                            ("Main", self.main_text), ("Model", self.model_text),
                            ("ModelMain", self.modelmain_text)):
            self.assertEqual(M.lint_balance(label, text), [])

    def test_blocked_banner_present(self) -> None:
        for name in ("Nand2Slice.hs", "Nand2Entry.hs", "Nand2NativeMain.hs",
                     "Nand2Model.hs", "Nand2ModelMain.hs"):
            text = (FIXTURES / name).read_text(encoding="utf-8")
            self.assertIn("blocked-on-nand-adoption", text, name)

    def test_no_other_fetch_primops(self) -> None:
        # Only the two D5 names may be referenced by corpus code (comments
        # may name others, as this one names fetchAdd/fetchOr/fetchXor).
        self.assertEqual(M.lint_no_other_fetch(self.slice_text, self.entry_text), [])


if __name__ == "__main__":
    unittest.main()
