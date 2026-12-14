#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 lint260 triad: ghcjvm-local-ccall shape in MstgLint.

Regression: pre-fix ffi016 replay lost the $fstable binder to pruning (no explicit
stable edge), so a rewrapped site referenced an undefined binder and a
three-argument payload passed the old label-only rule. Follow-up: duplicate
uses of one export are legal; only conflicting label<->wrapper mappings refuse.
The label is an opaque C symbol (no suffix guessing); stable must be the actual
$fstableZC top-level function of this module/unit; void# must be GHC.Internal.Prim
or GHC.Prim exactly; addr/state args resolve via the enclosing scope only.
Positive (+): standard shape, either exact void#, C alias, identical repeat.
Negative (-): conflicts, constructor/thunk stable, forged void
module, other-module/undefined/misnamed stable, unsafe, non-function,
reps/tycon, literal/lifted addr, non-void state, shadowed, rep-collision.
Mirror plus source pins against MstgLintCheck.hs (coordinator compiles).
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LINT = (ROOT / "native-hs/mstg/MstgLint.hs").read_text()
CHECK = (ROOT / "native-hs/mstg/MstgLintCheck.hs").read_text()

STABLE = "$fstableZC0ZCmainZCMainZCfin"
STABLE2 = "$fstableZC0ZCmainZCMainZCother"
UNIT, MOD = "main", "Main"
VOID_MODULES = {"GHC.Internal.Prim", "GHC.Prim"}

def errs(*, conv="ghcjvm-local-ccall", safety="safe", label="fin", is_fn=True,
         stable=(UNIT, MOD, STABLE), stable_bound=True, stable_fn=True,
         n_args=4, addr_reps=("addr", "addr"), void="local-empty",
         void_module="GHC.Internal.Prim", reps=(), tycon=None,
         sites=None, shadowed=False) -> list[str]:
    """Mirror of MstgLint.localCcallOpErrs + module pass, per site."""
    out: list[str] = []
    if conv != "ghcjvm-local-ccall":
        return ["static foreign needs label"] if not label else []
    if safety != "safe":
        out.append("local ccall export import requires safe")
    if not is_fn:
        out.append("local ccall export import requires a function")
    if n_args != 4:
        out.append("needs stable, two addr and void state arguments")
    if reps:
        out.append("physical reps must be empty")
    if tycon is not None:
        out.append("needs no result tycon")
    if n_args == 4:
        if stable is None:
            out.append("stable export argument must be a variable reference")
        else:
            if stable[:2] != (UNIT, MOD):
                out.append("top-level binder of this module")
            elif not stable_bound:
                out.append("stable export binder is not defined in this module")
            elif not stable_fn:
                out.append("stable export binder is not a top-level function")
            if not stable[2].startswith("$fstableZC"):
                out.append("lacks the $fstableZC wrapper prefix")
        for r in addr_reps:  # enclosing-scope reps only, never a global first match
            if r != "addr":
                out.append("addr argument must carry addr reps")
        if void == "int" or (void == "external-void#" and void_module not in VOID_MODULES):
            out.append("state argument must be void")
    for lab, wrappers in _group(sites or ((label, stable[2]),)):
        if len(wrappers) > 1:
            out.append("conflicting local ccall export label mapping")
    for wrap, labels in _group(tuple((w, l) for l, w in (sites or ((label, stable[2]),)))):
        if len(labels) > 1:
            out.append("conflicting local ccall stable export mapping")
    if shadowed:
        out.append("shadowed by nested binder")
    return out

def _group(pairs):
    grouped: dict[str, set[str]] = {}
    for key, val in pairs:
        grouped.setdefault(key, set()).add(val)
    return grouped.items()

class RegressionTest(unittest.TestCase):
    def test_regression_pruned_stable_binder_refused(self):
        self.assertIn("stable export binder is not defined", errs(stable_bound=False))
    def test_regression_old_three_arg_payload_refused(self):
        self.assertIn("needs stable, two addr and void state", errs(n_args=3))
    def test_regression_plain_ccall_unchanged_but_not_local(self):
        self.assertEqual(errs(conv="ccall", n_args=3), [])
        self.assertIn("static foreign needs label", errs(conv="ccall", label=""))
        self.assertNotEqual(errs(conv="ghcjvm-local-ccall", n_args=3), [])
    def test_regression_addr_from_unrelated_scope_refused(self):
        # Enclosing a1 is lifted; an unrelated scope's addr a1 must not admit it.
        self.assertIn("addr argument must carry addr reps", errs(addr_reps=("lifted", "addr")))

class PositiveTest(unittest.TestCase):
    def test_positive_standard_shape_admitted(self):
        self.assertEqual(errs(), [])
        self.assertEqual([errs(), errs(void="external-void#"), errs(void="external-void#", void_module="GHC.Prim")], [[], [], []])
    def test_positive_c_alias_label_not_derived_from_suffix(self):
        self.assertEqual(errs(label="fin_c_alias"), [])
    def test_positive_legal_repeat_use(self):
        self.assertEqual(errs(sites=(("fin", STABLE), ("fin", STABLE))), [])
    def test_positive_haskell_check_cases_exist(self):
        for label in ("valid-local-ccall", "valid-void-external", "valid-c-alias-label",
                      "valid-prim-void", "legal-repeat-use", "plain-ccall-unchanged",
                      "regression-pruned-stable", "regression-old-payload",
                      "forged-other-module", "conflicting-label", "conflicting-stable",
                      "forged-stable-constructor", "forged-stable-thunk",
                      "forged-void-module", "rep-collision-scope"):
            self.assertIn(f'"{label}"', CHECK)

class NegativeTest(unittest.TestCase):
    CASES = [  # (kwargs, expected refusal substring)
        (dict(safety="unsafe"), "requires safe"),
        (dict(is_fn=False), "requires a function"),
        (dict(reps=("lifted",)), "physical reps must be empty"),
        (dict(tycon="Int"), "needs no result tycon"),
        (dict(stable=("other", "Other", STABLE)), "top-level binder of this module"),
        (dict(stable=(UNIT, MOD, "$fstableGarbage")), "lacks the $fstableZC wrapper prefix"),
        (dict(stable_fn=False), "not a top-level function"),
        (dict(addr_reps=("literal", "addr")), "addr argument must carry addr reps"),
        (dict(void="int"), "state argument must be void"),
        (dict(void="external-void#", void_module="Fake.Prim"), "state argument must be void"),
        (dict(sites=(("fin", STABLE), ("fin", STABLE2))), "conflicting local ccall export label mapping"),
        (dict(sites=(("fin", STABLE), ("finAlias", STABLE))), "conflicting local ccall stable export mapping"),
        (dict(shadowed=True), "shadowed by nested binder"),
    ]
    def test_negative_forged_sites_refused(self):
        for kwargs, needle in self.CASES:
            with self.subTest(needle=needle):
                self.assertTrue(any(needle in e for e in errs(**kwargs)), kwargs)
    def test_negative_lint_source_pins(self):
        self.assertIn('localCcallConvention = "ghcjvm-local-ccall"', LINT)
        self.assertIn("MForeignStatic _ _ label _ | null label", LINT)  # plain rule intact
        self.assertIn("conv == localCcallConvention", LINT)
        self.assertIn('"$fstableZC" `isPrefixOf` miName sid', LINT)
        self.assertIn('[Just "GHC.Internal.Prim", Just "GHC.Prim"]', LINT)
        self.assertNotIn("ctxBinderReps", LINT)  # no module-wide first-match rep table
        for needle in ("stable export binder is not defined in this module",
                       "stable export binder is not a top-level function",
                       "physical reps must be empty", "needs no result tycon",
                       "conflicting local ccall export label mapping",
                       "conflicting local ccall stable export mapping",
                       "shadowed by nested binder", "$fstableZC"):
            self.assertIn(needle, LINT)
            self.assertIn(needle.split(":")[0][:40], CHECK + LINT)

if __name__ == "__main__":
    unittest.main()
