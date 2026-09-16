# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.1, §7.5, §7.6: the classifier, with controls.

Each positive predicate is checked on a small source compiled by the frontend
at both levels, next to a control source on which it must not hold. The
well-formedness rules and the `opt`/`opt_flags` refusal each have a planted
violation. The classifier is governor-owned (freeze §7.7); these tests are its
instrument coverage statement's evidence.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

SPEC = importlib.util.spec_from_file_location("goal0005_classify", ROOT / "scripts" / "goal0005_classify.py")
classify = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(classify)

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
TIMEOUT = 600
HEADER = "{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}\n"
IMPORTS = "import GHC.Exts\n"


def export(sources: dict[str, str], level: str, work: Path) -> list[dict]:
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for name, text in sources.items():
        (src / f"{name}.hs").write_text(text, encoding="utf-8")
    out = work / "jstg"
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(out), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[f"{n}.hs" for n in sources]], cwd=src, timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"frontend failed at {level}:\n{r.stderr}")
    return [json.loads(p.read_bytes()) for p in sorted(out.glob("*.jstg.json"))]


def module(name: str, body: str, exports: str = "entry") -> str:
    return f"-- SPDX-License-Identifier: Apache-2.0\n{HEADER}module {name} ({exports}) where\n{IMPORTS}{body}"


class Classified(unittest.TestCase):
    _cache: dict = {}
    _tmp = tempfile.TemporaryDirectory()

    @classmethod
    def reference(cls) -> dict[str, list[str]]:
        if "ref" not in cls._cache:
            ref = {}
            for level in classify.LEVELS:
                docs = export({"Ref": module("Ref", "entry :: Int# -> Int#\nentry n = n +# 1#\n")}, level,
                              Path(cls._tmp.name) / f"ref{level}")
                ref[level] = docs[0]["opt_flags"]
            cls._cache["ref"] = ref
        return cls._cache["ref"]

    def verdict(self, name: str, sources: dict[str, str]) -> dict:
        docs = {level: export(sources, level, Path(self._tmp.name) / f"{name}{level}") for level in classify.LEVELS}
        return classify.classify(f"{name}.entry", docs, self.reference())

    def assertCategory(self, verdict: dict, category: str, holds: bool) -> None:
        both = verdict["categories_at_both_levels"]
        self.assertEqual(category in both, holds, json.dumps(verdict["levels"], indent=1)[:2000])


class Predicates(Classified):
    def test_self_recursion_holds_for_a_top_level_self_call_only(self) -> None:
        deep = self.verdict("Deep", {"Deep": module("Deep",
            "down :: Int# -> Int#\ndown 0# = 0#\ndown k = 1# +# down (k -# 1#)\n{-# NOINLINE down #-}\n"
            "entry :: Int# -> Int#\nentry n = down n\n")})
        self.assertCategory(deep, "P08", True)
        flat = self.verdict("Flat", {"Flat": module("Flat", "entry :: Int# -> Int#\nentry n = n *# 3#\n")})
        self.assertCategory(flat, "P08", False)

    def test_local_known_function_holds_for_non_tail_local_recursion(self) -> None:
        local = self.verdict("Local", {"Local": module("Local",
            "entry :: Int# -> Int#\nentry n = let go :: Int# -> Int#\n"
            "              go 0# = n\n              go k = 1# +# go (k -# 1#)\n          in go n\n")})
        self.assertCategory(local, "P10", True)

    def test_a_local_function_used_as_a_value_is_not_a_local_known_function(self) -> None:
        """Control: a local function passed to another function disqualifies it."""
        passed = self.verdict("Passed", {"Passed": module("Passed",
            "twice :: (Int# -> Int#) -> Int# -> Int#\ntwice f x = f (f x)\n{-# NOINLINE twice #-}\n"
            "entry :: Int# -> Int#\nentry n = let add :: Int# -> Int#\n              add k = k +# n\n"
            "          in twice add 0#\n")})
        self.assertCategory(passed, "P10", False)

    def test_multi_value_return_holds_for_an_unboxed_tuple(self) -> None:
        tup = self.verdict("Tup", {"Tup": module("Tup",
            "split :: Int# -> (# Int#, Int# #)\nsplit k = (# quotInt# k 7#, remInt# k 7# #)\n{-# NOINLINE split #-}\n"
            "entry :: Int# -> Int#\nentry n = case split n of (# q, r #) -> q +# r\n")})
        self.assertCategory(tup, "P11", True)

    def test_r2_holds_when_one_module_builds_and_matches_another_modules_constructor(self) -> None:
        lib = module("Lib", "data T = A Int# | B Int#\npick :: T -> T -> T\n"
                     "pick x y = case x of { A k -> case k ># 0# of { 1# -> x; _ -> y }; B _ -> y }\n"
                     "{-# NOINLINE pick #-}\n", exports="T (..), pick")
        use = module("Use", "import Lib\nentry :: Int# -> Int#\n"
                     "entry n = case pick (A n) (B 1#) of { A x -> x; B y -> 0# -# y }\n")
        v = self.verdict("Use", {"Lib": lib, "Use": use})
        self.assertCategory(v, "P12", True)
        self.assertTrue(v["r2_at_both_levels"], json.dumps(v["levels"], indent=1)[:2000])

    def test_r2_does_not_hold_when_the_other_module_only_is_matched(self) -> None:
        """Control: the constructor is built in its own module and only matched across the boundary."""
        lib = module("Lib2", "data T = A Int# | B Int#\nmk :: Int# -> T\n"
                     "mk k = case k ># 0# of { 1# -> A k; _ -> B k }\n{-# NOINLINE mk #-}\n", exports="T (..), mk")
        use = module("Use2", "import Lib2\nentry :: Int# -> Int#\nentry n = case mk n of { A x -> x; B y -> 0# -# y }\n")
        v = self.verdict("Use2", {"Lib2": lib, "Use2": use})
        self.assertFalse(v["r2_at_both_levels"], json.dumps(v["levels"], indent=1)[:2000])


class WellFormedness(Classified):
    def test_a_non_literal_divisor_is_reported(self) -> None:
        v = self.verdict("Div", {"Div": module("Div", "entry :: Int# -> Int#\nentry n = quotInt# 100# n\n")})
        self.assertTrue(any("divisor" in e for lv in classify.LEVELS for e in v["levels"][lv]["wellformed_errors"]), v)

    def test_a_literal_divisor_is_well_formed(self) -> None:
        """Control."""
        v = self.verdict("Lit", {"Lit": module("Lit", "entry :: Int# -> Int#\nentry n = quotInt# n 7#\n")})
        self.assertEqual([e for lv in classify.LEVELS for e in v["levels"][lv]["wellformed_errors"]], [], v)


class LiteralMagnitude(unittest.TestCase):
    """freeze §7.1: a floating literal bounds an operand only at magnitude <= 2^53."""

    @staticmethod
    def double(bits: int) -> dict:
        return {"l": "double", "bits": f"{bits:016x}"}

    @staticmethod
    def float32(bits: int) -> dict:
        return {"l": "float", "bits": f"{bits:08x}"}

    def test_boundaries(self) -> None:
        two53 = (1023 + 53) << 52                    # exactly 2^53
        cases = [
            (self.double(two53), True),
            (self.double(two53 | 1), False),          # just above 2^53
            (self.double(0x3FF8000000000000), True),  # 1.5
            (self.double(0x8000000000000000), True),  # -0.0
            (self.double(0x0000000000000001), True),  # smallest subnormal
            (self.double(0x7FF0000000000000), False), # +infinity
            (self.double(0x7FF8000000000000), False), # NaN
            (self.float32((127 + 53) << 23), True),   # 2^53 as Float#
            (self.float32(((127 + 53) << 23) | 1), False),
            (self.float32(0x7F800000), False),        # +infinity
            ({"l": "number", "type": "int", "value": "3"}, False),
        ]
        for lit, want in cases:
            with self.subTest(lit=lit):
                self.assertEqual(classify.literal_bounded(lit), want)


class WithinCategory(unittest.TestCase):
    """freeze §7.5: programs of one category differ in a named component, or in primops (declared bound)."""

    BASE = {"primops": ["+#"], "reps": ["int"], "alt_types": ["prim"], "known_tail_calls": "0",
            "known_nontail_calls": "1", "join_points": "0", "recursive_join_points": "0",
            "local_known_functions": "0", "largest_local_group": "0", "multi_value_returns": "0",
            "constructors_same_module": "1", "constructors_other_module": "0",
            "constructors_other_unit": "0", "modules": "1"}

    def test_every_category_names_vector_components(self) -> None:
        self.assertEqual(sorted(classify.NAMED_COMPONENTS), [f"P{i:02}" for i in range(1, 13)])
        for category, keys in classify.NAMED_COMPONENTS.items():
            self.assertLessEqual(set(keys), set(self.BASE), category)

    def test_a_named_component_difference_counts(self) -> None:
        other = dict(self.BASE, constructors_same_module="many")
        self.assertEqual(classify.within_category("P05", self.BASE, other), "named")

    def test_a_primop_only_difference_is_the_declared_bound(self) -> None:
        other = dict(self.BASE, primops=["+#", "-#"])
        self.assertEqual(classify.within_category("P05", self.BASE, other), "primops")

    def test_a_difference_elsewhere_does_not_count(self) -> None:
        """Control: a component P05's predicate does not name leaves the pair not distinct."""
        other = dict(self.BASE, modules="many", known_nontail_calls="many")
        self.assertEqual(classify.within_category("P05", self.BASE, other), "same")


class LoopBodies(Classified):
    """freeze §9: the classifier finds non-tail calls inside loop bodies."""

    BUMP = "bump :: Int# -> Int#\nbump k = k *# 3# +# 1#\n{-# NOINLINE bump #-}\n"

    def loops(self, name: str, body: str) -> dict:
        sources = {name: module(name, self.BUMP + body)}
        docs = {level: export(sources, level, Path(self._tmp.name) / f"{name}{level}") for level in classify.LEVELS}
        return classify.loops(f"{name}.entry", docs)

    def test_a_pure_tail_loop_has_no_non_tail_call_in_its_body(self) -> None:
        """Control for the next test."""
        found = self.loops("TailLoop", "loop :: Int# -> Int# -> Int#\nloop 0# acc = acc\n"
                           "loop k acc = loop (k -# 1#) (acc +# k)\n{-# NOINLINE loop #-}\n"
                           "entry :: Int# -> Int#\nentry n = loop n 0#\n")
        for level, facts in found.items():
            self.assertTrue(facts["functions"], (level, facts))
            self.assertEqual(set(facts["functions"].values()), {0}, (level, facts))

    def test_a_non_tail_call_inside_a_tail_loop_is_found(self) -> None:
        found = self.loops("BumpLoop", "loop :: Int# -> Int# -> Int#\nloop 0# acc = acc\n"
                           "loop k acc = loop (k -# 1#) (bump acc)\n{-# NOINLINE loop #-}\n"
                           "entry :: Int# -> Int#\nentry n = loop n 0#\n")
        for level, facts in found.items():
            self.assertTrue(any(v > 0 for v in facts["functions"].values()), (level, facts))

    def test_a_pure_join_loop_has_no_non_tail_call_in_its_body(self) -> None:
        """Control for the next test."""
        found = self.loops("JoinLoop", "entry :: Int# -> Int#\nentry n =\n  let go i acc = case i ==# n of\n"
                           "        1# -> acc\n        _ -> go (i +# 1#) (acc +# i)\n   in go 0# 0#\n")
        for level, facts in found.items():
            self.assertTrue(facts["joins"], (level, facts))
            self.assertEqual(set(facts["joins"].values()), {0}, (level, facts))

    def test_a_non_tail_call_inside_a_join_loop_is_found(self) -> None:
        found = self.loops("BumpJoin", "entry :: Int# -> Int#\nentry n =\n  let go i acc = case i ==# n of\n"
                           "        1# -> acc\n        _ -> go (i +# 1#) (bump acc)\n   in go 0# 0#\n")
        for level, facts in found.items():
            self.assertTrue(any(v > 0 for v in facts["joins"].values()), (level, facts))


class Refusals(Classified):
    def test_a_document_whose_flags_differ_from_the_reference_is_refused(self) -> None:
        sources = {"Prag": "-- SPDX-License-Identifier: Apache-2.0\n{-# OPTIONS_GHC -O1 #-}\n" + HEADER +
                   "module Prag (entry) where\n" + IMPORTS + "entry :: Int# -> Int#\nentry n = n +# 2#\n"}
        docs = {level: export(sources, level, Path(self._tmp.name) / f"prag{level}") for level in classify.LEVELS}
        with self.assertRaises(classify.Refused):
            classify.classify("Prag.entry", docs, self.reference())

    def test_the_pragma_scan_finds_options_in_any_case(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            a = Path(tmp) / "A.hs"
            a.write_text("{-# options_ghc -fmax-worker-args=0 #-}\nmodule A where\n")
            b = Path(tmp) / "B.hs"
            b.write_text("{-# LANGUAGE MagicHash #-}\nmodule B where\n")
            self.assertEqual(classify.scan_pragmas([a, b]), [str(a)])


if __name__ == "__main__":
    unittest.main()
